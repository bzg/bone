(ns bone.digest-test
  "Integration tests for bone.digest.
  Each test creates a temporary Datalevin DB, digests a few emails
  through bone.digest/process-email!, and verifies reports, commands,
  threading, votes, and permissions."
  {:clj-kondo/config '{:lint-as {bone.digest-test/with-db clojure.core/fn}}}
  (:require [clojure.string :as str]
            [clojure.test :refer [are deftest is testing]]
            [datalevin.core :as d]
            [bone.commands :as commands]
            [bone.common :as common]
            [bone.lookup :as lookup]
            [bone.digest :as digest]
            [bone.tracking :as tracking]
            [bone.test-helpers :as th]))

;; ---------------------------------------------------------------------------
;; Helpers
;; ---------------------------------------------------------------------------

(defn- get-report
  "Pull a report by message-id, including the qualified-relation reverse refs.
  After the qualified-links refactor: :report/superseded-by(-target) and
  :report/related are gone -- see :rel/_from / :rel/_to instead."
  [db message-id]
  (when-let [eid (lookup/report-eid db message-id)]
    (d/pull db
          '[:report/type :report/version :report/topic-value
            :report/patch-seq :report/patch-source :report/message-id
            {:report/patches [:patch/filename :patch/source :patch/author
                              :patch/subject :patch/date :patch/text]}
            :report/acked :report/owned :report/closed
            :report/close-reason
            :report/urgent :report/important
            :report/deadline-value :report/expiry-value
            :report/trailers
            :report/acked-address :report/owned-address
            :report/closed-address :report/urgent-address
            :report/important-address
            {:report/descendants [:email/message-id]}
            {:rel/_from [:rel/kind :rel/active? :rel/setter :rel/posed-at :rel/value
                         {:rel/to [:db/id :report/type :report/message-id
                                   {:report/email [:email/subject]}]}]}
            {:rel/_to [:rel/kind :rel/active? :rel/setter :rel/posed-at :rel/value
                       {:rel/from [:db/id :report/type :report/message-id
                                   {:report/email [:email/subject]}]}]}
            {:report/series [:series/id :series/expected :series/closed
                             {:series/patches [:db/id]}
                             {:series/cover-letter [:email/message-id]}]}
            {:report/email [:email/subject :email/author-address
                            :email/headers-edn]}]
          eid)))

;; --- Test helpers to aggregate :rel/* facts for assertion convenience ---

(defn- active-out-rels
  "All active outgoing relations of `kind` from `report-pull`."
  [report-pull kind]
  (->> (:rel/_from report-pull)
       (filter :rel/active?)
       (filter #(= kind (:rel/kind %)))))

(defn- all-related
  "Aggregate-related accessor: collects every report linked via
  :related-to (canonical may live on either side), :resolves/:resolved-by,
  or :supersedes/:superseded-by -- mirrors what a bidirectional
  :report/related ref would surface."
  [report-pull]
  (let [outs (->> (:rel/_from report-pull)
                  (filter :rel/active?)
                  (map :rel/to))
        ins  (->> (:rel/_to report-pull)
                  (filter :rel/active?)
                  (map :rel/from))]
    (vec (distinct (concat outs ins)))))

(defn- superseded-by-target [report-pull]
  (some-> (first (active-out-rels report-pull :supersedes)) :rel/to))

(defn- report-exists? [db message-id]
  (some? (lookup/report-eid db message-id)))

(defn- get-votes
  "Return all votes for a report as a seq of {:value :voter} maps."
  [db message-id]
  (let [rid (lookup/report-eid db message-id)]
    (when rid
      (mapv (fn [[val voter]]
              {:value val :voter voter})
            (d/q '[:find ?val ?voter :in $ ?r
                   :where [?v :vote/report ?r] [?v :vote/value ?val] [?v :vote/voter ?voter]]
                 db rid)))))

(defn- get-series-by-id [db sid]
  (when-let [eid (d/q '[:find ?s . :in $ ?sid :where [?s :series/id ?sid]] db sid)]
    (d/pull db
            '[:series/id :series/topic :series/sender :series/expected
              :series/closed :series/patches
              {:series/cover-letter [:email/message-id]}]
            eid)))

(defn- series-patch-count [db sid]
  (when-let [eid (d/q '[:find ?s . :in $ ?sid :where [?s :series/id ?sid]] db sid)]
    (count (d/q '[:find [?r ...] :in $ ?s :where [?s :series/patches ?r]]
                db eid))))

(defn- get-participant
  "Return the participant entity for a given source and email address, or nil."
  [db source-name email]
  (let [k (str source-name ":" (.toLowerCase email))]
    (when-let [eid (d/q '[:find ?e . :in $ ?k :where [?e :participant/key ?k]] db k)]
      (d/pull db '[:participant/key :participant/source :participant/email
                   :participant/name :participant/since :participant/contributor-since]
              eid))))

;; ---------------------------------------------------------------------------
;; Fixture data
;; ---------------------------------------------------------------------------

(def source-map {"direct"      {:maintainers ["admin@test.org" "maint@test.org"]
                                :source-type :mailbox
                                :to "direct@test.org"}
                 "public-list" {:maintainers ["admin@test.org" "maint@test.org"]
                                :source-type :mailing-list
                                :list "list.test.org"}
                 "no-triggers" {:maintainers ["admin@test.org" "maint@test.org"]
                                :source-type :mailbox
                                :to "no-triggers@test.org"
                                :patch-triggers? false}})

(def sources [{:name "public-list"
               :list "list.test.org"}
              {:name "direct"
               :to "direct@test.org"}
              {:name "no-triggers"
               :to "no-triggers@test.org"
               :patch-triggers? false}])

;; ---------------------------------------------------------------------------
;; DB setup / teardown
;; ---------------------------------------------------------------------------

(defn- setup-db! []
  (let [db-path (str "/tmp/bone-test-" (System/nanoTime))
        conn    (d/get-conn db-path common/bone-schema)]
    {:conn conn :db-path db-path}))

(def ^:private teardown! th/teardown!)

(defmacro ^:private with-db
  "Run `body` with `conn` bound to a fresh, empty test database."
  [[conn] & body]
  `(let [ctx# (setup-db!)
         ~conn (:conn ctx#)]
     (try ~@body
          (finally (teardown! ctx#)))))

;; ---------------------------------------------------------------------------
;; Pending-thread (out-of-order delivery rescue)
;; ---------------------------------------------------------------------------

(defn- mk-email
  "Build a minimal email entity map.  :html is a body only available
  as text extracted from HTML, :headers a headers-edn string."
  [{:keys [mid subject from date in-reply-to refs body html attachments headers]}]
  (let [refs-vec    (vec refs)
        ancestor    (vec (distinct (cond-> refs-vec
                                     (and in-reply-to (not (some #{in-reply-to} refs-vec)))
                                     (conj in-reply-to))))]
    (cond-> {:email/message-id      mid
             :email/message-id-hash (common/mid-hash mid)
             :email/subject         subject
             :email/from-address    from
             :email/author-address  from
             :email/date-sent       date
             :email/ingested-at     date}
      (not html)         (assoc :email/body-text (or body ""))
      html               (assoc :email/body-text-from-html html)
      attachments        (assoc :email/attachments attachments)
      headers            (assoc :email/headers-edn headers)
      in-reply-to        (assoc :email/in-reply-to in-reply-to)
      (seq refs)         (assoc :email/references (str/join " " refs))
      (seq ancestor)     (assoc :email/ancestor-mid-hashes
                                (mapv common/mid-hash ancestor)))))

(defn- store-and-process!
  "Insert an email entity, then run digest/process-email! on it."
  [conn email-map source-name]
  (let [email-with-source (assoc email-map :email/source source-name)]
    (d/transact! conn [email-with-source])
    (let [eid (lookup/email-eid (d/db conn) (:email/message-id email-map))
          email (d/pull (d/db conn) digest/email-pull-pattern eid)]
      (digest/process-email! conn source-map sources email))))

(defn- pending? [db mid]
  (boolean
   (when-let [e (lookup/email-eid db mid)]
     (:email/pending-thread? (d/pull db [:email/pending-thread?] e)))))

;; ---------------------------------------------------------------------------
;; Scenario helpers: a few mails, digested in order, then asserted on.
;; ---------------------------------------------------------------------------

(defn- mid [id] (str "<" id "@test.org>"))

(def ^:private a-diff
  "diff --git a/f.el b/f.el\n--- a/f.el\n+++ b/f.el\n@@ -1,3 +1,3 @@\n-old\n+new\n")

(defn- patch-file [filename]
  [{:attachment/filename filename
    :attachment/content-type "text/x-patch"
    :attachment/data a-diff}])

(def ^:private list-headers "{\"List-Id\" \"<list.test.org>\"}")

(def ^:private mail-clock
  "Hours elapsed since the first scenario mail: each mail is dated
  one hour after the previous one, across calls and tests."
  (atom 0))

(defn- digest-mails!
  "Store and digest `mails` in order on `source`, one hour apart.  A
  mail is [id from subject body & opts]: `id` and `from` are expanded
  to <id@test.org> and from@test.org; opts are :re (the id it replies
  to), :refs (ids, default [re]) and mk-email's :html, :attachments
  and :headers."
  [conn source & mails]
  (doseq [[id from subject body & {:keys [re refs] :as opts}] mails]
    (store-and-process!
     conn
     (mk-email (merge {:mid         (mid id)
                       :from        (str from "@test.org")
                       :subject     subject
                       :body        body
                       :date        (java.util.Date. (+ 1767261600000
                                                       (* 3600000 (swap! mail-clock inc))))
                       :in-reply-to (some-> re mid)
                       :refs        (map mid (or refs (when re [re])))}
                      (select-keys opts [:html :attachments :headers])))
     source)))

(defn- report [conn id] (get-report (d/db conn) (mid id)))

(defn- related? [conn a b]
  (boolean (some #(= (mid b) (:report/message-id %)) (all-related (report conn a)))))

;; ---------------------------------------------------------------------------
;; Commands, end to end
;; ---------------------------------------------------------------------------

(deftest barewords-update-the-nearest-report
  (with-db [conn]
    (testing "a bug acked, flagged, owned then fixed over three replies"
      (digest-mails! conn "direct"
                     ["b"  "user"  "[BUG 9.7] agenda crashes" "Steps.\n"]
                     ["b1" "maint" "Re: [BUG 9.7] agenda crashes" "Confirmed.\nUrgent.\n" :re "b"]
                     ["b2" "maint" "Re: [BUG 9.7] agenda crashes" "Owned.\n" :re "b1" :refs ["b" "b1"]]
                     ["b3" "maint" "Re: [BUG 9.7] agenda crashes" "Fixed.\n" :re "b2" :refs ["b" "b1" "b2"]])
      (let [r (report conn "b")]
        (is (= :bug (:report/type r)))
        (is (= "9.7" (:report/topic-value r)))
        (is (some? (:report/acked r)))
        (is (some? (:report/owned r)))
        (is (some? (:report/urgent r)))
        (is (= :resolved (:report/close-reason r)))
        (is (= 3 (count (:report/descendants r))))))
    (testing "a request fixed, an announcement canceled"
      (digest-mails! conn "direct"
                     ["r"  "maint" "[TODO] New backend" "Proposal.\n"]
                     ["r1" "admin" "Re: [TODO] New backend" "Fixed.\n" :re "r"]
                     ["a"  "admin" "[ANN] Guidelines" "See the wiki.\n"]
                     ["a1" "admin" "Re: [ANN] Guidelines" "Canceled.\n" :re "a"])
      (is (= :resolved (:report/close-reason (report conn "r"))))
      (is (= :canceled (:report/close-reason (report conn "a")))))
    (testing "Important., a plain reply, then a patch for the bug"
      (digest-mails! conn "direct"
                     ["i"  "user"  "[BUG] Slow export" "Slow.\n"]
                     ["i1" "maint" "Re: [BUG] Slow export" "Important.\n" :re "i"]
                     ["i2" "admin" "Re: [BUG] Slow export" "Noted.\n" :re "i1" :refs ["i" "i1"]]
                     ["i3" "user"  "[PATCH] Fix slow export" (str "A fix.\n\n" a-diff) :re "i"])
      (let [r (report conn "i")]
        (is (some? (:report/important r)))
        (is (= 3 (count (:report/descendants r)))))
      (is (= :patch (:report/type (report conn "i3"))))
      (is (related? conn "i3" "i"))
      (is (related? conn "i" "i3")))))

(deftest barewords-need-a-line-start-and-a-fitting-type
  (with-db [conn]
    (digest-mails! conn "direct"
                   ["p"  "user"  "[BUG] Punctuation" "Steps.\n"]
                   ["p1" "maint" "Re: [BUG] Punctuation" "Approved;\n" :re "p"]
                   ["n"  "user"  "[BUG] Inline word" "The status is open.\n"]
                   ["n1" "maint" "Re: [BUG] Inline word" "I think this should be Fixed. But not yet.\n" :re "n"]
                   ["a"  "admin" "[ANN] An announcement" "Hello.\n"]
                   ["a1" "maint" "Re: [ANN] An announcement" "Approved.\nOwned.\nUrgent.\n" :re "a"]
                   ["h"  "user"  "[BUG] HTML-only body" nil :html "Bug from HTML email.\n"]
                   ["h1" "maint" "Re: [BUG] HTML-only body" nil :html "Confirmed.\n" :re "h"])
    (testing "a command may end with any punctuation"
      (is (some? (:report/acked (report conn "p")))))
    (testing "a command word inside a sentence is prose"
      (is (nil? (:report/closed (report conn "n")))))
    (testing "an announcement is neither acked nor owned, but can be urgent"
      (let [r (report conn "a")]
        (is (nil? (:report/acked r)))
        (is (nil? (:report/owned r)))
        (is (some? (:report/urgent r)))))
    (testing "the text extracted from an HTML-only mail is read like a text body"
      (let [r (report conn "h")]
        (is (= :bug (:report/type r)))
        (is (some? (:report/acked r)))))))

(deftest references-alone-thread-a-reply
  (with-db [conn]
    (digest-mails! conn "direct"
                   ["b"  "user"  "[BUG] strict tag" "Strict tag.\n"]
                   ["b1" "maint" "Re: [BUG] strict tag" "Confirmed.\n" :refs ["b"]]
                   ["b2" "maint" "Re: Re: [BUG] strict tag" "Fixed,\n" :re "b1" :refs ["b" "b1"]])
    (let [r (report conn "b")]
      (is (some? (:report/acked r)) "References without In-Reply-To reach the report")
      (is (some? (:report/closed r)) "a reply to a reply reaches it too")
      (is (= 2 (count (:report/descendants r)))))))

(deftest votes-are-counted-once-per-voter
  (with-db [conn]
    (digest-mails! conn "direct"
                   ["q"  "maint"  "[POLL] Drop Emacs 27?" "Please vote.\n"]
                   ["q1" "voter1" "Re: [POLL] Drop Emacs 27?" "+1\n" :re "q"]
                   ["q2" "voter2" "Re: [POLL] Drop Emacs 27?" "-1\n" :re "q"]
                   ["q3" "voter1" "Re: [POLL] Drop Emacs 27?" "+1\n" :re "q"]
                   ["f"  "maint"    "[POLL] Vote formats" "Please vote.\n"]
                   ["f1" "voter1"   "Re: [POLL] Vote formats" "+1, great idea\n" :re "f"]
                   ["f2" "voter2"   "Re: [POLL] Vote formats" "1+\n" :re "f"]
                   ["f3" "user"     "Re: [POLL] Vote formats" "1-\n" :re "f"]
                   ["f4" "admin"    "Re: [POLL] Vote formats" "+10 people agree\n" :re "f"]
                   ["f5" "newadmin" "Re: [POLL] Vote formats" "+0\n" :re "f"])
    (testing "a second +1 from the same voter does not add a vote"
      (is (= #{{:value :up :voter "voter1@test.org"} {:value :down :voter "voter2@test.org"}}
             (set (get-votes (d/db conn) (mid "q")))))
      (is (= 3 (count (:report/descendants (report conn "q"))))))
    (testing "+1, 1+, 1- and +0 vote; +10 does not"
      (is (= #{{:value :up :voter "voter1@test.org"} {:value :up :voter "voter2@test.org"}
               {:value :down :voter "user@test.org"} {:value :null :voter "newadmin@test.org"}}
             (set (get-votes (d/db conn) (mid "f"))))))))

(deftest by-lines-credit-a-third-party
  (with-db [conn]
    (digest-mails! conn "direct"
                   ["b"  "user"  "[BUG] Directives" "Broken.\n"]
                   ["b1" "maint" "Re: [BUG] Directives" "Acked-by: reviewer@test.org\n" :re "b"]
                   ["b2" "maint" "Re: [BUG] Directives" "Owned-by: fixer@test.org\n" :re "b"]
                   ["b3" "user"  "Re: [BUG] Directives" "Closed-by: someone@test.org\n" :re "b"]
                   ["b4" "maint" "Re: [BUG] Directives" "Not acked\n" :re "b"])
    (let [r (report conn "b")]
      (is (= "reviewer@test.org" (:report/acked-address r)))
      (is (= "fixer@test.org" (:report/owned-address r)))
      (is (= "someone@test.org" (:report/closed-address r)))
      (is (= :resolved (:report/close-reason r)) "Closed-by: closes as resolved")
      (is (some? (:report/acked r))
          "Not acked on a closed report does not apply: only reopening does"))))

(deftest lines-of-one-mail-apply-in-order
  (with-db [conn]
    (digest-mails! conn "direct"
                   ["l"  "user"  "[BUG] Last one wins" "A bug.\n"]
                   ["l1" "admin" "Re: [BUG] Last one wins" "Acked-by: someone@test.org\nNot acked\n" :re "l"]
                   ["m"  "user"  "[BUG] Mixed" "A bug.\n"]
                   ["m1" "maint" "Re: [BUG] Mixed" "Confirmed.\nOwned-by: fixer@test.org\n" :re "m"]
                   ["m2" "maint" "Re: [BUG] Mixed" "Fixed.\nNot closed\n" :re "m"]
                   ["m3" "maint" "Re: [BUG] Mixed" "Confirmed.\nTopics: regression\n" :re "m"])
    (testing "a set then its retraction in one mail leave nothing"
      (is (nil? (:report/acked (report conn "l")))))
    (testing "a word and a line in one mail both apply; a line wins over a word"
      (let [r (report conn "m")]
        (is (some? (:report/acked r)))
        (is (= "fixer@test.org" (:report/owned-address r)))
        (is (nil? (:report/closed r)) "Fixed. then Not closed leaves the report open")
        (is (nil? (:report/close-reason r)))
        (is (= "regression" (:report/topic-value r)))))))

(deftest deadline-is-set-moved-and-cleared
  (with-db [conn]
    (digest-mails! conn "direct"
                   ["d"  "user"  "[BUG] Deadline" "A bug.\n"]
                   ["d1" "admin" "Re: [BUG] Deadline" "Confirmed.\nDeadline: 2026-06-01\n" :re "d"]
                   ["d2" "admin" "Re: [BUG] Deadline" "Deadline: 2026-09-01\n" :re "d"])
    (let [r (report conn "d")]
      (is (some? (:report/acked r)))
      (is (= (common/parse-iso-date "2026-09-01") (:report/deadline-value r))))
    (digest-mails! conn "direct"
                   ["d3" "admin" "Re: [BUG] Deadline" "No deadline\n" :re "d"])
    (is (nil? (:report/deadline-value (report conn "d"))))))

(deftest not-closed-undoes-a-supersession
  (with-db [conn]
    (digest-mails! conn "direct"
                   ["x"  "user"  "[BUG] Encoding edge case" "Fails.\n"]
                   ["y"  "user"  "[BUG] Input validation" "Broader.\n"]
                   ["x1" "admin" "Re: [BUG] Encoding edge case" "Superseded-by: <y@test.org>\n" :re "x"])
    (is (= (mid "y") (:report/message-id (superseded-by-target (report conn "x")))))
    (digest-mails! conn "direct"
                   ["x2" "admin" "Re: [BUG] Encoding edge case" "A separate issue.\nNot closed\n" :re "x"])
    (let [r (report conn "x")]
      (is (nil? (:report/closed r)))
      (is (nil? (:report/close-reason r)))
      (is (nil? (superseded-by-target r)))
      (is (not (related? conn "x" "y")) "the related link goes with the supersession")
      (is (not (related? conn "y" "x"))))))

(deftest opposite-supersessions-last-one-wins
  (with-db [conn]
    (digest-mails! conn "direct"
                   ["f"  "user" "[BUG] Fifth report" "Narrow.\n"]
                   ["g"  "user" "[BUG] Sixth report" "Broader.\nSupersedes: <f@test.org>\n"]
                   ["g1" "user" "Re: [BUG] Sixth report" "The other one was better.\nSuperseded-by: <f@test.org>\n" :re "g"])
    (let [f (report conn "f")
          g (report conn "g")]
      (is (nil? (:report/closed f)) "the first supersession is undone")
      (is (nil? (:report/close-reason f)))
      (is (= :superseded (:report/close-reason g)))
      (is (= (mid "f") (:report/message-id (superseded-by-target g))))
      (is (related? conn "g" "f")))))

(deftest a-mail-opening-a-report-annotates-it-but-does-not-change-its-state
  (with-db [conn]
    (digest-mails! conn "direct"
                   ["p" "user" "[PATCH] ox-html: fix links"
                    (str "Handle nil.\n\nFixed the regression introduced in 9.7.\n---\n" a-diff)]
                   ["b" "user" "[BUG] Export fails"
                    "Owned by nobody yet.\nClosed source tools are not affected.\nUrgent.\nDeadline: 2026-06-01\n"]
                   ["q" "user" "[POLL] Drop Emacs 27?" "+1\n"]
                   ["o" "user" "[BUG] Old report" "Old.\n"]
                   ["n" "user" "[BUG] New report" "Superseded-by: <o@test.org>\nRelated-to: <b@test.org>\n"])
    (testing "a commit message starting a line with a closing word does not close its patch"
      (is (nil? (:report/closed (report conn "p")))))
    (testing "triggers of the opening mail are ignored, its annotations apply"
      (let [r (report conn "b")]
        (is (nil? (:report/owned r)))
        (is (nil? (:report/closed r)))
        (is (some? (:report/urgent r)))
        (is (= (common/parse-iso-date "2026-06-01") (:report/deadline-value r)))))
    (testing "the author of a request does not vote by opening it"
      (is (empty? (get-votes (d/db conn) (mid "q")))))
    (testing "a new report cannot declare itself superseded, but can relate itself"
      (is (nil? (:report/closed (report conn "n"))))
      (is (related? conn "n" "b")))))

(deftest a-mail-without-author-carries-no-command
  (with-db [conn]
    (digest-mails! conn "direct"
                   ["b" "user" "[BUG] One" "First.\n"]
                   ["y" "user" "[BUG] Two" "Second.\n"])
    (store-and-process! conn
                        (dissoc (mk-email {:mid (mid "r") :subject "Re: [BUG] One"
                                           :date #inst "2026-06-01" :in-reply-to (mid "b")
                                           :refs [(mid "b")]
                                           :body "Duplicate-of: <y@test.org>\nRelated-to: <y@test.org>\nClosed.\n"})
                                :email/from-address :email/author-address)
                        "direct")
    (let [r (report conn "b")]
      (is (= [(mid "r")] (mapv :email/message-id (:report/descendants r)))
          "the reply is threaded")
      (is (nil? (:report/closed r)) "but none of its commands apply")
      (is (not (related? conn "b" "y"))))))

;; ---------------------------------------------------------------------------
;; Who may do what, and through which channel
;; ---------------------------------------------------------------------------

(deftest restricted-types-need-a-maintainer
  (with-db [conn]
    (digest-mails! conn "direct"
                   ["a" "user"  "[ANN] My cool thing" "Look.\n"]
                   ["r" "user"  "[REL 10.0] User release" "Out.\n"]
                   ["c" "user"  "[CHG 10.0] User change" "Changed.\n"]
                   ["m" "admin" "[ANN] Org Meetup" "Join us!\n"])
    (is (nil? (report conn "a")))
    (is (nil? (report conn "r")))
    (is (nil? (report conn "c")))
    (is (= :announcement (:report/type (report conn "m"))))))

(deftest a-release-closes-and-links-its-changes
  (with-db [conn]
    (digest-mails! conn "direct"
                   ["c1" "admin" "[CHG 10.0] New export format" "JSON.\n"]
                   ["c2" "admin" "[CHG 10.0] Config syntax" "EDN.\n"]
                   ["r"  "admin" "[REL 10.0] Version 10.0 released" "Out.\n"])
    (is (= "10.0" (:report/version (report conn "r"))))
    (doseq [c ["c1" "c2"]]
      (is (= "10.0" (:report/version (report conn c))))
      (is (= :resolved (:report/close-reason (report conn c))))
      (is (related? conn "r" c))
      (is (related? conn c "r")))))

(deftest a-private-reply-does-not-touch-a-list-report
  (with-db [conn]
    (digest-mails! conn "public-list"
                   ["l"  "user"  "[BUG] Via the list" "A bug.\n" :headers list-headers]
                   ["l1" "admin" "Re: [BUG] Via the list" "Confirmed.\n" :re "l" :headers list-headers]
                   ["l2" "admin" "Re: [BUG] Via the list" "Owned.\n" :re "l"])
    (let [r (report conn "l")]
      (is (= [(mid "l1")] (mapv :email/message-id (:report/descendants r)))
          "the reply sent off-list is not threaded")
      (is (some? (:report/acked r)))
      (is (nil? (:report/owned r)) "nor are its commands applied"))))

(deftest an-email-without-source-is-skipped
  (with-db [conn]
    (d/transact! conn [(mk-email {:mid (mid "s") :subject "[BUG] No source"
                                  :from "user@test.org" :date #inst "2026-01-01"
                                  :body "A bug.\n"})])
    (digest/process-email! conn source-map sources
                           (d/pull (d/db conn) digest/email-pull-pattern
                                   (lookup/email-eid (d/db conn) (mid "s"))))
    (is (nil? (report conn "s")))))

(deftest participants-are-recorded-per-source
  (with-db [conn]
    (digest-mails! conn "direct"
                   ["b"  "user"     "[BUG] A bug" "A bug.\n"]
                   ["b1" "maint"    "Re: [BUG] A bug" "Confirmed.\n" :re "b"]
                   ["b2" "newadmin" "Re: [BUG] A bug" "Closed.\n" :re "b"]
                   ["b3" "lurker"   "Re: [BUG] A bug" "Me too.\n" :re "b"]
                   ["p"  "user"     "[PATCH] A patch" (str "A patch.\n\n" a-diff)])
    (digest-mails! conn "public-list"
                   ["l" "user" "[BUG] Via the list" "A bug.\n" :headers list-headers])
    (let [db (d/db conn)]
      (testing "a reporter is a participant; a patch makes them a contributor"
        (let [p (get-participant db "direct" "user@test.org")]
          (is (inst? (:participant/since p)))
          (is (inst? (:participant/contributor-since p)))))
      (testing "so is whoever sends a command, without being a contributor"
        (is (some? (get-participant db "direct" "maint@test.org")))
        (let [p (get-participant db "direct" "newadmin@test.org")]
          (is (some? p))
          (is (nil? (:participant/contributor-since p)))))
      (testing "a reply without command does not make a participant"
        (is (nil? (get-participant db "direct" "lurker@test.org"))))
      (testing "one entity per source and address"
        (is (= 1 (d/q '[:find (count ?e) .
                        :where
                        [?e :participant/email "user@test.org"]
                        [?e :participant/source "direct"]]
                      db)))
        (is (some? (get-participant db "public-list" "user@test.org")))))))

;; ---------------------------------------------------------------------------
;; Patches: credits and revisions
;; ---------------------------------------------------------------------------

(deftest a-patch-in-reply-credits-its-sender-on-the-bug
  (with-db [conn]
    (testing "a reply attaching a patch acks and owns the bug"
      (digest-mails! conn "direct"
                     ["b"  "user"  "[BUG] Obscure failure" "No fix yet.\n"]
                     ["b1" "fixer" "Re: [BUG] Obscure failure" "A candidate fix.\n"
                      :re "b" :attachments (patch-file "fix-obscure.patch")])
      (let [r (report conn "b")]
        (is (= "fixer@test.org" (:report/acked-address r)))
        (is (= "fixer@test.org" (:report/owned-address r)))))
    (testing "the reporter sending the patch owns the bug but cannot ack it"
      (digest-mails! conn "direct"
                     ["c"  "carol" "[BUG] Off-by-one" "Drops the last char.\n"]
                     ["c1" "carol" "Re: [BUG] Off-by-one" "The fix.\n"
                      :re "c" :attachments (patch-file "fix-parser.patch")])
      (let [r (report conn "c")]
        (is (nil? (:report/acked r)))
        (is (= "carol@test.org" (:report/owned-address r)))))
    (testing "an owner already set is kept"
      (digest-mails! conn "direct"
                     ["o"  "user"  "[BUG] Starvation" "Starves.\n"]
                     ["o1" "admin" "Re: [BUG] Starvation" "Owned.\n" :re "o"]
                     ["o2" "fixer" "Re: [BUG] Starvation" "A fix.\n"
                      :re "o" :attachments (patch-file "fix-starvation.patch")])
      (is (= "admin@test.org" (:report/owned-address (report conn "o")))))
    (testing "a root [BUG] with a patch attached credits nobody, and keeps the patch"
      (digest-mails! conn "direct"
                     ["s" "user" "[BUG] Crash on save" "A crash, and a candidate fix.\n"
                      :attachments
                      [{:attachment/filename "fix-save-crash.patch"
                        :attachment/content-type "text/x-patch"
                        :attachment/data (str "From 0123456789abcdef0123456789abcdef01234567 Mon Sep 17 00:00:00 2026\n"
                                              "From: User A <user-a@test.org>\n"
                                              "Subject: Fix crash on save\n"
                                              "Date: Tue, 10 Mar 2026 09:00:00 +0000\n\n"
                                              a-diff)}]])
      (let [r (report conn "s")
            [p :as patches] (:report/patches r)]
        (is (= :bug (:report/type r)) "the label decides")
        (is (nil? (:report/acked r)))
        (is (nil? (:report/owned r)))
        (is (= 1 (count patches)))
        (is (= "fix-save-crash.patch" (:patch/filename p)))
        (is (= :attachment (:patch/source p)))
        (is (= "User A <user-a@test.org>" (:patch/author p)) "format-patch headers are stored")
        (is (= "Fix crash on save" (:patch/subject p)))))
    (testing "with :patch-triggers? false, the patch is linked but credits nobody"
      (digest-mails! conn "no-triggers"
                     ["n"  "user" "[BUG] Segfault" "Crashes.\n"]
                     ["n1" "dev"  "Re: [PATCH] fix segfault" "Patch attached.\n"
                      :re "n" :attachments (patch-file "fix-segfault.patch")])
      (let [r (report conn "n")]
        (is (= :patch (:report/type (report conn "n1"))))
        (is (related? conn "n1" "n"))
        (is (nil? (:report/acked r)))
        (is (nil? (:report/owned r)))
        (is (nil? (:report/closed r)))))))

(deftest acking-needs-a-second-party
  (with-db [conn]
    (digest-mails! conn "direct"
                   ["b"  "alice" "[BUG] Memory growth" "Heap grows.\n"]
                   ["b1" "alice" "Re: [BUG] Memory growth" "Acked.\nOwned.\n" :re "b"]
                   ["b2" "bob"   "Re: [BUG] Memory growth" "Confirmed, I see it too.\n" :re "b"])
    (let [r (report conn "b")]
      (is (= "bob@test.org" (:report/acked-address r)) "the reporter's own ack was dropped")
      (is (= "alice@test.org" (:report/owned-address r)) "owning one's own bug is allowed"))))

(deftest a-reply-with-the-same-subject-supersedes-the-patch
  (with-db [conn]
    (testing "three revisions in a row, each closing the previous one"
      (digest-mails! conn "public-list"
                     ["v1" "dev" "[PATCH] A new feature" (str "First version.\n\n" a-diff)
                      :headers list-headers]
                     ["v2" "dev" "Re: [PATCH] A new feature" "Updated version.\n" :re "v1"
                      :headers list-headers :attachments (patch-file "feature-v2.patch")]
                     ["v3" "dev" "Re: [PATCH] A new feature" "Third version.\n" :re "v2"
                      :refs ["v1" "v2"]
                      :headers list-headers :attachments (patch-file "feature-v3.patch")])
      (let [r1 (report conn "v1")
            r2 (report conn "v2")]
        (is (= :superseded (:report/close-reason r1)))
        (is (= (mid "v2") (:report/message-id (superseded-by-target r1))))
        (is (nil? (:report/acked r1)) "a revision does not credit the patch it replaces")
        (is (nil? (:report/owned r1)))
        (is (= :superseded (:report/close-reason r2)))
        (is (= (mid "v3") (:report/message-id (superseded-by-target r2))))
        (is (nil? (:report/closed (report conn "v3"))))))
    (testing "attachments named -v1 and -v2 are the same patch, not different ones"
      (digest-mails! conn "public-list"
                     ["e1" "dev" "[PATCH] Improve error handling" "My change.\n"
                      :headers list-headers :attachments (patch-file "errors-v1.patch")]
                     ["e2" "dev" "Re: [PATCH] Improve error handling" "Updated diff.\n" :re "e1"
                      :headers list-headers :attachments (patch-file "errors-v2.patch")])
      (is (= (mid "e2") (:report/message-id (superseded-by-target (report conn "e1")))))
      (is (nil? (:report/closed (report conn "e2")))))))

(deftest a-revision-hands-its-commands-to-the-patch-it-replaces
  (with-db [conn]
    (digest-mails! conn "direct"
                   ["v1" "carol" "[PATCH parser] Refactor tokenizer" (str "Initial.\n\n" a-diff)
                    :attachments (patch-file "v1.patch")]
                   ["v2" "eve" "Re: [PATCH parser] Refactor tokenizer"
                    "Updated version.\nTopics: lexer.\nImportant.\n"
                    :re "v1" :attachments (patch-file "v2.patch")])
    (let [r1 (report conn "v1")
          r2 (report conn "v2")]
      (is (= :patch (:report/type r2)))
      (is (= "parser lexer" (:report/topic-value r1)) "Topics: lands on the nearest report")
      (is (some? (:report/important r1)))
      (is (= "parser" (:report/topic-value r2)) "the new report keeps its own label topic")
      (is (nil? (:report/important r2)))
      (is (some? (:report/series r1))
          "a mail carrying several patches gets a series of its own"))))

;; ---------------------------------------------------------------------------
;; Series
;; ---------------------------------------------------------------------------

(deftest a-series-gathers-its-patches
  (with-db [conn]
    (testing "a cover letter and its patches, related to one another"
      (digest-mails! conn "direct"
                     ["c"  "user" "[PATCH parser 0/3] Rewrite the parser" "Intro.\n"]
                     ["c1" "user" "[PATCH parser 1/3] Tokenizer" (str "One.\n\n" a-diff) :re "c"]
                     ["c2" "user" "[PATCH parser 2/3] AST builder" (str "Two.\n\n" a-diff) :re "c"]
                     ["c3" "user" "[PATCH parser 3/3] Renderer" (str "Three.\n\n" a-diff) :re "c"])
      (let [s (get-series-by-id (d/db conn) "parser|user@test.org|3")]
        (is (= "parser" (:series/topic s)))
        (is (= 3 (:series/expected s)))
        (is (= (mid "c") (get-in s [:series/cover-letter :email/message-id])))
        (is (= 3 (count (:series/patches s))))
        (is (nil? (:series/closed s)) "only a re-roll closes a series"))
      (is (= "1/3" (:report/patch-seq (report conn "c1"))))
      (is (related? conn "c1" "c2"))
      (is (related? conn "c1" "c3"))
      (is (related? conn "c3" "c1")))
    (testing "threading holds a series together when each subject has its own topic"
      (digest-mails! conn "direct"
                     ["o"  "kana" "[PATCH 0/2] orgweb: minor style fixes" "Cover.\n"]
                     ["o1" "kana" "[PATCH 1/2] org-demo.html: canonical URL" (str "One.\n\n" a-diff) :re "o"]
                     ["o2" "kana" "[PATCH 2/2] css: fix horizontal scroll" (str "Two.\n\n" a-diff) :re "o"])
      (let [s (get-series-by-id (d/db conn) "orgweb|kana@test.org|2")]
        (is (= (mid "o") (get-in s [:series/cover-letter :email/message-id])))
        (is (= 2 (count (:series/patches s)))))
      (is (= "orgweb|kana@test.org|2" (:series/id (:report/series (report conn "o1")))))
      (is (= "orgweb|kana@test.org|2" (:series/id (:report/series (report conn "o2"))))))
    (testing "without cover letter, by sender: another sender's 1/2 is another series"
      (digest-mails! conn "direct"
                     ["k1" "user"   "[PATCH cleanup 1/2] Remove dead code" (str "One.\n\n" a-diff)]
                     ["k2" "user"   "[PATCH cleanup 2/2] Update docs" (str "Two.\n\n" a-diff) :re "k1"]
                     ["k3" "voter1" "[PATCH cleanup 1/2] Alternative cleanup" (str "Other.\n\n" a-diff)])
      (let [s1 (:series/id (:report/series (report conn "k1")))]
        (is (some? s1))
        (is (= s1 (:series/id (:report/series (report conn "k2")))))
        (is (related? conn "k1" "k2"))
        (is (related? conn "k2" "k1"))
        (is (not= s1 (:series/id (:report/series (report conn "k3")))))))))

(deftest pending-thread-in-order-typical
  (testing "In-order: a root is never pending; a reply arriving after its
            parent is not pending either and its command applies."
    (let [{:keys [conn] :as ctx} (setup-db!)]
      (try
        (store-and-process! conn
                            (mk-email {:mid "<inord-1@test.org>"
                                       :subject "[BUG] crash"
                                       :from "user@test.org"
                                       :date #inst "2026-05-01T10:00:00"
                                       :body "broken\n"})
                            "direct")
        (store-and-process! conn
                            (mk-email {:mid "<inord-2@test.org>"
                                       :subject "Re: [BUG] crash"
                                       :from "admin@test.org"
                                       :date #inst "2026-05-01T11:00:00"
                                       :in-reply-to "<inord-1@test.org>"
                                       :body "Closed.\n"})
                            "direct")
        (let [db (d/db conn)
              r  (get-report db "<inord-1@test.org>")]
          (is (false? (pending? db "<inord-1@test.org>"))
              "A root email (no In-Reply-To) is never pending")
          (is (some? r) "Bug report created")
          (is (false? (pending? db "<inord-2@test.org>"))
              "Reply with resolved IRT should not be pending")
          (is (some? (:report/closed r)) "Bug should be closed by the reply"))
        (finally
          (teardown! ctx))))))

(deftest pending-thread-out-of-order-rescue
  (testing "Out-of-order : reply ingested before parent => pending, then retried."
    (let [{:keys [conn] :as ctx} (setup-db!)]
      (try
        ;; 1. Reply arrives first, parent missing => flagged pending,
        ;;    command not applied yet.
        (store-and-process! conn
                            (mk-email {:mid "<ooo-reply@test.org>"
                                       :subject "Re: [BUG] crash"
                                       :from "admin@test.org"
                                       :date #inst "2026-05-01T11:00:00"
                                       :in-reply-to "<ooo-bug@test.org>"
                                       :body "Closed.\n"})
                            "direct")
        (let [db (d/db conn)]
          (is (true? (pending? db "<ooo-reply@test.org>"))
              "Reply should be flagged pending while IRT is absent")
          (is (not (report-exists? db "<ooo-bug@test.org>"))
              "No report yet for the missing parent"))

        ;; 2. Parent arrives => its post-process retry hook should re-process
        ;;    the pending reply and apply the command.
        (store-and-process! conn
                            (mk-email {:mid "<ooo-bug@test.org>"
                                       :subject "[BUG] crash"
                                       :from "user@test.org"
                                       :date #inst "2026-05-01T10:00:00"
                                       :body "broken\n"})
                            "direct")
        (let [db (d/db conn)
              r  (get-report db "<ooo-bug@test.org>")]
          (is (false? (pending? db "<ooo-reply@test.org>"))
              "Pending flag must be cleared after retry")
          (is (some? (:report/closed r))
              "Bug should now be closed via the retried 'Closed.' trigger"))
        (finally
          (teardown! ctx))))))

(deftest carrier-dispatch-supersedes-applies-to-new-report
  (testing "A reply that creates a new report AND carries Supersedes:
            <external-mid> applies the relation to the new report
            (closes the external target), not to the thread parent."
    (let [{:keys [conn] :as ctx} (setup-db!)]
      (try
        ;; 1. Old bug (will be superseded).
        (store-and-process! conn
                            (mk-email {:mid "<old-bug@test.org>"
                                       :subject "[BUG] narrow framing"
                                       :from "alice@test.org"
                                       :date #inst "2026-05-01T10:00:00"
                                       :body "narrow report\n"})
                            "direct")
        ;; 2. Unrelated parent thread (will be the In-Reply-To target).
        (store-and-process! conn
                            (mk-email {:mid "<thread-root@test.org>"
                                       :subject "[BUG] something else"
                                       :from "bob@test.org"
                                       :date #inst "2026-05-01T11:00:00"
                                       :body "another bug\n"})
                            "direct")
        ;; 3. A reply that itself opens a new [BUG] and supersedes the
        ;;    old bug from step 1.  Before the carrier loosening the
        ;;    Supersedes: would have been dispatched to <thread-root>
        ;;    (the nearest report in the thread), where it would have
        ;;    no useful meaning.  With the loosening it lands on the
        ;;    new report and closes <old-bug>.
        (store-and-process! conn
                            (mk-email {:mid "<new-bug@test.org>"
                                       :subject "[BUG] broader framing"
                                       :from "carol@test.org"
                                       :date #inst "2026-05-01T12:00:00"
                                       :in-reply-to "<thread-root@test.org>"
                                       :body "Supersedes: <old-bug@test.org>\n"})
                            "direct")
        (let [db (d/db conn)
              old   (get-report db "<old-bug@test.org>")
              new   (get-report db "<new-bug@test.org>")
              root  (get-report db "<thread-root@test.org>")]
          (is (some? new)        "new report was created")
          (is (= :bug (:report/type new)))
          (is (some? (:report/closed old))
              "old bug was closed via Supersedes: from the new report's body")
          (is (= :superseded (:report/close-reason old)))
          (is (nil? (:report/closed root))
              "the thread parent (unrelated to the supersede) is untouched"))
        (finally
          (teardown! ctx))))))

(deftest oversized-mid-thread-and-close
  (testing "A report whose Message-ID far exceeds the LMDB key limit is
            stored, threaded, and closable: every mid-keyed lookup goes
            through the fixed-length hash (regression: MDB_BAD_VALSIZE
            used to lose the closing reply)."
    (let [{:keys [conn] :as ctx} (setup-db!)
          long-mid (str "<" (apply str (repeat 400 "a")) "@x>")]
      (try
        (store-and-process! conn
                            (mk-email {:mid long-mid
                                       :subject "[BUG] pathological mid"
                                       :from "alice@test.org"
                                       :date #inst "2026-05-01T10:00:00"
                                       :body "broken\n"})
                            "direct")
        (is (report-exists? (d/db conn) long-mid)
            "report created under an oversized mid")
        (store-and-process! conn
                            (mk-email {:mid "<closer@test.org>"
                                       :subject "Re: [BUG] pathological mid"
                                       :from "alice@test.org"
                                       :date #inst "2026-05-02T10:00:00"
                                       :in-reply-to long-mid
                                       :body "Fixed.\n"})
                            "direct")
        (let [r (get-report (d/db conn) long-mid)]
          (is (some? (:report/closed r))
              "closing reply resolved the report across the oversized mid")
          (is (= :resolved (:report/close-reason r))))
        (finally
          (teardown! ctx))))))

(deftest reply-to-absent-parent-defers-commands-until-rescue
  (testing "A reply that creates a report while its (long-mid) parent is
            absent from the DB goes pending: its body commands are
            deferred, then applied when the parent arrives and the
            rescue re-processes the reply."
    (let [{:keys [conn] :as ctx} (setup-db!)
          parent-mid (str "<" (apply str (repeat 250 "p")) "@x>")]
      (try
        (store-and-process! conn
                            (mk-email {:mid "<deferred-bug@test.org>"
                                       :subject "[BUG] deferred flags"
                                       :from "alice@test.org"
                                       :date #inst "2026-05-02T10:00:00"
                                       :in-reply-to parent-mid
                                       :body "Important.\n"})
                            "direct")
        (let [r (get-report (d/db conn) "<deferred-bug@test.org>")]
          (is (some? r) "report is created in Phase 2 even when pending")
          (is (nil? (:report/important r)) "commands deferred while pending"))
        (is (true? (pending? (d/db conn) "<deferred-bug@test.org>")))
        ;; The parent arrives late: the rescue re-processes the reply.
        (store-and-process! conn
                            (mk-email {:mid parent-mid
                                       :subject "long-mid thread root"
                                       :from "bob@test.org"
                                       :date #inst "2026-05-01T10:00:00"
                                       :body "root\n"})
                            "direct")
        (is (false? (pending? (d/db conn) "<deferred-bug@test.org>"))
            "reply rescued once the parent is stored")
        (is (some? (:report/important
                    (get-report (d/db conn) "<deferred-bug@test.org>")))
            "deferred Important. applied after the rescue")
        (finally
          (teardown! ctx))))))

(deftest pending-thread-references-anchor
  (testing "Reply with missing IRT but a known References ancestor is threaded immediately."
    (let [{:keys [conn] :as ctx} (setup-db!)]
      (try
        ;; 1. Root bug, ingested first => creates a report.
        (store-and-process! conn
                            (mk-email {:mid "<shared-bug@test.org>"
                                       :subject "[BUG] flaky"
                                       :from "user@test.org"
                                       :date #inst "2026-05-01T10:00:00"
                                       :body "broken\n"})
                            "direct")
        ;; 2. Reply whose IRT points to a missing intermediate, but
        ;;    References include the root => no longer pending: the
        ;;    References ancestor anchors the thread.
        (store-and-process! conn
                            (mk-email {:mid "<shared-reply@test.org>"
                                       :subject "Re: [BUG] flaky"
                                       :from "admin@test.org"
                                       :date #inst "2026-05-01T12:00:00"
                                       :in-reply-to "<shared-mid@test.org>"
                                       :refs ["<shared-bug@test.org>"]
                                       :body "Closed.\n"})
                            "direct")
        (let [db (d/db conn)
              r  (get-report db "<shared-bug@test.org>")]
          (is (false? (pending? db "<shared-reply@test.org>"))
              "Reply must not be pending -- References ancestor is in DB")
          (is (some? (:report/closed r))
              "Root bug must be closed by the Closed. trigger right away"))
        (finally
          (teardown! ctx))))))

(deftest pending-thread-splice-through-stored
  (testing "thread-lookup splices through a stored pending intermediate to reach the report."
    (let [{:keys [conn] :as ctx} (setup-db!)]
      (try
        ;; 1. Root bug => report exists.
        (store-and-process! conn
                            (mk-email {:mid "<spl-bug@test.org>"
                                       :subject "[BUG] flaky"
                                       :from "user@test.org"
                                       :date #inst "2026-05-01T10:00:00"
                                       :body "broken\n"})
                            "direct")
        ;; 2. An intermediate reply arrives BUT its own IRT points to
        ;;    a missing message (and no References) => flagged pending,
        ;;    *not* attached as a descendant of the bug report.
        (store-and-process! conn
                            (mk-email {:mid "<spl-mid@test.org>"
                                       :subject "Re: [BUG] flaky"
                                       :from "admin@test.org"
                                       :date #inst "2026-05-01T11:00:00"
                                       :in-reply-to "<spl-missing@test.org>"
                                       :body "tracking\n"})
                            "direct")
        ;; Sanity check: intermediate is pending and not attached.
        (is (true? (pending? (d/db conn) "<spl-mid@test.org>"))
            "Setup: intermediate must be pending (its IRT is unknown)")
        ;; 3. Final reply with IRT = the stored pending intermediate
        ;;    (no References). With splicing, thread-lookup walks
        ;;    through the pending intermediate's own ancestor mids and
        ;;    reaches the bug report -- so Closed. applies.
        (store-and-process! conn
                            (mk-email {:mid "<spl-final@test.org>"
                                       :subject "Re: [BUG] flaky"
                                       :from "admin@test.org"
                                       :date #inst "2026-05-01T12:00:00"
                                       :in-reply-to "<spl-mid@test.org>"
                                       :refs ["<spl-bug@test.org>"]
                                       :body "Closed.\n"})
                            "direct")
        (let [db (d/db conn)
              r  (get-report db "<spl-bug@test.org>")]
          (is (false? (pending? db "<spl-final@test.org>"))
              "Final reply not pending -- the stored pending intermediate anchors it")
          (is (some? (:report/closed r))
              "Closed. must reach the bug via splicing through the pending intermediate"))
        (finally
          (teardown! ctx))))))

(deftest pending-thread-splice-no-references
  (testing "Splicing also works when the final reply has no References at all."
    ;; This is the PavoDive case: a late reply whose only ancestor mid
    ;; is the immediate parent, and that parent itself is stored but
    ;; pending (broken by a missing IRT of its own).
    (let [{:keys [conn] :as ctx} (setup-db!)]
      (try
        (store-and-process! conn
                            (mk-email {:mid "<nr-bug@test.org>"
                                       :subject "[BUG] flaky"
                                       :from "user@test.org"
                                       :date #inst "2026-05-01T10:00:00"
                                       :body "broken\n"})
                            "direct")
        (store-and-process! conn
                            (mk-email {:mid "<nr-mid@test.org>"
                                       :subject "Re: [BUG] flaky"
                                       :from "admin@test.org"
                                       :date #inst "2026-05-01T11:00:00"
                                       :in-reply-to "<nr-missing@test.org>"
                                       :refs ["<nr-bug@test.org>"
                                              "<nr-missing@test.org>"]
                                       :body "tracking\n"})
                            "direct")
        ;; Intermediate has a known References ancestor (the bug), so
        ;; with (1) it's NOT pending and is attached as a descendant.
        (is (false? (pending? (d/db conn) "<nr-mid@test.org>"))
            "Intermediate must be threaded via its References anchor")
        ;; Final reply with NO References, IRT to the intermediate.
        (store-and-process! conn
                            (mk-email {:mid "<nr-final@test.org>"
                                       :subject "Re: [BUG] flaky"
                                       :from "admin@test.org"
                                       :date #inst "2026-05-01T12:00:00"
                                       :in-reply-to "<nr-mid@test.org>"
                                       :body "Closed.\n"})
                            "direct")
        (let [db (d/db conn)
              r  (get-report db "<nr-bug@test.org>")]
          (is (false? (pending? db "<nr-final@test.org>"))
              "Final reply is anchored via its IRT (stored intermediate)")
          (is (some? (:report/closed r))
              "Bug closed via the chain: final -> intermediate -> bug"))
        (finally
          (teardown! ctx))))))

(deftest pending-thread-ttl-flush-respects-the-window
  (testing "TTL flush forces processing of pending emails older than the window only."
    (let [{:keys [conn] :as ctx} (setup-db!)]
      (try
        ;; Create a root report so threading has something to attach to.
        (store-and-process! conn
                            (mk-email {:mid "<ttl-bug@test.org>"
                                       :subject "[BUG] orphan"
                                       :from "user@test.org"
                                       :date #inst "2026-04-01T10:00:00"
                                       :body "broken\n"})
                            "direct")
        ;; Reply whose IRT target never arrives -- manually backdate
        ;; ingested-at to simulate an old pending email.
        (let [old-date #inst "2026-04-01T11:00:00"]
          (d/transact! conn
                       [(assoc (mk-email {:mid "<ttl-orphan@test.org>"
                                          :subject "Re: [BUG] orphan"
                                          :from "admin@test.org"
                                          :date old-date
                                          :in-reply-to "<never-arrives@test.org>"
                                          :refs ["<ttl-bug@test.org>"]
                                          :body "Closed.\n"})
                               :email/source "direct"
                               :email/pending-thread? true
                               :email/ingested-at old-date)]))
        (is (true? (pending? (d/db conn) "<ttl-orphan@test.org>"))
            "Setup: orphan should be pending")

        ;; A window wider than the orphan's age leaves it alone.
        (digest/flush-stale-pending! conn source-map sources 100000)
        (is (true? (pending? (d/db conn) "<ttl-orphan@test.org>"))
            "A pending email younger than the window stays pending")

        ;; A 1-day window: the orphan is older than that.
        (digest/flush-stale-pending! conn source-map sources 1)

        (let [db (d/db conn)
              r  (get-report db "<ttl-bug@test.org>")]
          (is (false? (pending? db "<ttl-orphan@test.org>"))
              "Pending flag cleared by TTL flush")
          (is (some? (:report/closed r))
              "Command applied to the available ancestor report after TTL flush"))
        (finally
          (teardown! ctx))))))

;; ---------------------------------------------------------------------------
;; Patch-series cover-letter broadcast
;; ---------------------------------------------------------------------------

(deftest cover-letter-broadcast
  (testing "Commands sent in reply to a patch-series cover letter
            propagate to every patch of the series, EXCEPT relation
            commands which stay on the cover only."
    (let [{:keys [conn] :as ctx} (setup-db!)]
      (try
        ;; A standalone bug to be used as the Related-to target.
        (store-and-process! conn
                            (mk-email {:mid "<other-bug@test.org>"
                                       :subject "[BUG] unrelated thing"
                                       :from "third@test.org"
                                       :date #inst "2026-06-01T08:00:00"
                                       :body "another report\n"})
                            "direct")
        ;; Cover letter (0/3) + 3 patches.
        (store-and-process! conn
                            (mk-email {:mid "<cov@test.org>"
                                       :subject "[PATCH cl 0/3] Refactor X"
                                       :from "user@test.org"
                                       :date #inst "2026-06-01T10:00:00"
                                       :body "Series intro.\n"})
                            "direct")
        (doseq [i [1 2 3]]
          (store-and-process! conn
                              (mk-email {:mid (str "<p" i "@test.org>")
                                         :subject (str "[PATCH cl " i "/3] step " i)
                                         :from "user@test.org"
                                         :date #inst "2026-06-01T10:01:00"
                                         :in-reply-to "<cov@test.org>"
                                         :body (str "step " i "\n\n"
                                                    "diff --git a/x.clj b/x.clj\n"
                                                    "--- a/x.clj\n+++ b/x.clj\n"
                                                    "@@ -1,1 +1,1 @@\n-a\n+b\n")})
                              "direct"))
        ;; Reply to the cover with a mix of broadcastable commands
        ;; and one relation command.
        (store-and-process! conn
                            (mk-email {:mid "<rev@test.org>"
                                       :subject "Re: [PATCH cl 0/3] Refactor X"
                                       :from "admin@test.org"
                                       :date #inst "2026-06-02T09:00:00"
                                       :in-reply-to "<cov@test.org>"
                                       :body (str "Acked.\n"
                                                  "Deadline: 30d\n"
                                                  "Related-to: <other-bug@test.org>\n")})
                            "direct")

        (let [db    (d/db conn)
              cover (get-report db "<cov@test.org>")
              p1    (get-report db "<p1@test.org>")
              p2    (get-report db "<p2@test.org>")
              p3    (get-report db "<p3@test.org>")
              related-to-other? (fn [r]
                                  (some #(= "<other-bug@test.org>"
                                            (:report/message-id %))
                                        (all-related r)))]
          (testing "Acked. propagates to cover and every patch"
            (is (some? (:report/acked cover)) "cover acked")
            (is (some? (:report/acked p1))    "patch 1/3 acked")
            (is (some? (:report/acked p2))    "patch 2/3 acked")
            (is (some? (:report/acked p3))    "patch 3/3 acked"))
          (testing "Deadline: propagates to cover and every patch"
            (is (some? (:report/deadline-value cover)) "cover has deadline")
            (is (some? (:report/deadline-value p1))    "patch 1/3 has deadline")
            (is (some? (:report/deadline-value p2))    "patch 2/3 has deadline")
            (is (some? (:report/deadline-value p3))    "patch 3/3 has deadline"))
          (testing "Related-to stays on the cover only"
            (is (related-to-other? cover)
                "cover is related-to the target bug")
            (is (not (related-to-other? p1))
                "patch 1/3 has no relation to the target")
            (is (not (related-to-other? p2))
                "patch 2/3 has no relation to the target")
            (is (not (related-to-other? p3))
                "patch 3/3 has no relation to the target")))
        (finally
          (teardown! ctx))))))

(deftest series-restart-keeps-own-cover-series
  (testing "A re-roll posted with a fresh cover letter supersedes the
            old series WITHOUT closing the series its own cover just
            created: the numbered patches join the cover's series, and
            a close command on the cover reaches them."
    (let [{:keys [conn] :as ctx} (setup-db!)]
      (try
        ;; A bug the v1 series resolves: 1/3 replies to it.
        (store-and-process! conn
                            (mk-email {:mid "<sr-bug@test.org>"
                                       :subject "[BUG] steps are wrong"
                                       :from "reporter@test.org"
                                       :date #inst "2026-06-09T10:00:00"
                                       :body "They are.\n"})
                            "direct")
        ;; v1 series without a cover: 1/3 in reply to the bug, 2/3 reply (aborted).
        (store-and-process! conn
                            (mk-email {:mid "<sr-v1-1@test.org>"
                                       :subject "[PATCH t 1/3] step a"
                                       :from "user@test.org"
                                       :date #inst "2026-06-10T10:00:00"
                                       :in-reply-to "<sr-bug@test.org>"
                                       :body (str "step a\n\n"
                                                  "diff --git a/z.clj b/z.clj\n"
                                                  "--- a/z.clj\n+++ b/z.clj\n"
                                                  "@@ -1,1 +1,1 @@\n-a\n+b\n")})
                            "direct")
        (store-and-process! conn
                            (mk-email {:mid "<sr-v1-2@test.org>"
                                       :subject "[PATCH t 2/3] step b"
                                       :from "user@test.org"
                                       :date #inst "2026-06-10T10:01:00"
                                       :in-reply-to "<sr-v1-1@test.org>"
                                       :body (str "step b\n\n"
                                                  "diff --git a/z.clj b/z.clj\n"
                                                  "--- a/z.clj\n+++ b/z.clj\n"
                                                  "@@ -1,1 +1,1 @@\n-b\n+c\n")})
                            "direct")
        ;; v2 re-roll: new thread with a cover, patches reply to it.
        (store-and-process! conn
                            (mk-email {:mid "<sr-cov@test.org>"
                                       :subject "[PATCH t v2 0/2] revamp"
                                       :from "user@test.org"
                                       :date #inst "2026-06-11T10:00:00"
                                       :body "Series v2\n"})
                            "direct")
        (doseq [i [1 2]]
          (store-and-process! conn
                              (mk-email {:mid (str "<sr-v2-" i "@test.org>")
                                         :subject (str "[PATCH t v2 " i "/2] step " i)
                                         :from "user@test.org"
                                         :date #inst "2026-06-11T10:01:00"
                                         :in-reply-to "<sr-cov@test.org>"
                                         :body (str "step " i "\n\n"
                                                    "diff --git a/z.clj b/z.clj\n"
                                                    "--- a/z.clj\n+++ b/z.clj\n"
                                                    "@@ -1,1 +1,1 @@\n-a\n+b\n")})
                              "direct"))
        (let [db (d/db conn)
              v2 (get-series-by-id db "t|user@test.org|2")
              v1-1 (get-report db "<sr-v1-1@test.org>")]
          (testing "old v1 series is closed by the restart, its patches superseded by the restarting patch"
            (is (some? (:series/closed (get-series-by-id db "t|user@test.org|3"))))
            (is (= :superseded (:report/close-reason v1-1)))
            (is (= :superseded (:report/close-reason (get-report db "<sr-v1-2@test.org>"))))
            (is (= "<sr-v2-1@test.org>"
                   (:report/message-id (superseded-by-target v1-1)))))
          (testing "v2 patches join their own cover's series, still open"
            (is (nil? (:series/closed v2)))
            (is (= "<sr-cov@test.org>"
                   (get-in v2 [:series/cover-letter :email/message-id])))
            (is (= 2 (series-patch-count db "t|user@test.org|2")))
            (is (nil? (get-series-by-id db "t|user@test.org|2#2"))
                "no orphan series is created for the numbered patches")))
        ;; Applied. on the cover must now reach both patches.
        (store-and-process! conn
                            (mk-email {:mid "<sr-applied@test.org>"
                                       :subject "Re: [PATCH t v2 0/2] revamp"
                                       :from "admin@test.org"
                                       :date #inst "2026-06-12T09:00:00"
                                       :in-reply-to "<sr-cov@test.org>"
                                       :body "Applied. Thanks!\n"})
                            "direct")
        (let [db (d/db conn)
              cover (get-report db "<sr-cov@test.org>")
              p1    (get-report db "<sr-v2-1@test.org>")
              p2    (get-report db "<sr-v2-2@test.org>")]
          (is (= :resolved (:report/close-reason cover)) "cover closed")
          (is (= :resolved (:report/close-reason p1)) "patch 1/2 closed via cover broadcast")
          (is (= :resolved (:report/close-reason p2)) "patch 2/2 closed via cover broadcast")
          (is (= :resolved (:report/close-reason (get-report db "<sr-bug@test.org>")))
              "the bug v1 resolved closes with v2: the restart handed the link over"))
        (finally
          (teardown! ctx))))))

(deftest cover-letter-broadcast-supersede
  (testing "Superseded-by: on a cover letter supersedes every patch:
            each report closes with reason :superseded and points to
            the same target via :rel/supersedes."
    (let [{:keys [conn] :as ctx} (setup-db!)]
      (try
        ;; The Superseded-by: target must be a :patch (cross-type
        ;; supersede is rejected by the same-type check).
        (store-and-process! conn
                            (mk-email {:mid "<target-bug@test.org>"
                                       :subject "[PATCH replacement 1/1] the fix"
                                       :from "third@test.org"
                                       :date #inst "2026-06-05T08:00:00"
                                       :body (str "the fix\n\n"
                                                  "diff --git a/y.clj b/y.clj\n"
                                                  "--- a/y.clj\n+++ b/y.clj\n"
                                                  "@@ -1,1 +1,1 @@\n-a\n+b\n")})
                            "direct")
        (store-and-process! conn
                            (mk-email {:mid "<cov3@test.org>"
                                       :subject "[PATCH t3 0/2] old series"
                                       :from "user@test.org"
                                       :date #inst "2026-06-05T10:00:00"
                                       :body "Series\n"})
                            "direct")
        (doseq [i [1 2]]
          (store-and-process! conn
                              (mk-email {:mid (str "<r" i "@test.org>")
                                         :subject (str "[PATCH t3 " i "/2] step " i)
                                         :from "user@test.org"
                                         :date #inst "2026-06-05T10:01:00"
                                         :in-reply-to "<cov3@test.org>"
                                         :body (str "step " i "\n\n"
                                                    "diff --git a/z.clj b/z.clj\n"
                                                    "--- a/z.clj\n+++ b/z.clj\n"
                                                    "@@ -1,1 +1,1 @@\n-a\n+b\n")})
                              "direct"))
        (store-and-process! conn
                            (mk-email {:mid "<sup-rev@test.org>"
                                       :subject "Re: [PATCH t3 0/2] old series"
                                       :from "admin@test.org"
                                       :date #inst "2026-06-06T09:00:00"
                                       :in-reply-to "<cov3@test.org>"
                                       :body "Superseded-by: <target-bug@test.org>\n"})
                            "direct")
        (let [db    (d/db conn)
              cover (get-report db "<cov3@test.org>")
              r1    (get-report db "<r1@test.org>")
              r2    (get-report db "<r2@test.org>")
              target-mid (fn [r]
                           (some-> (superseded-by-target r) :report/message-id))]
          (doseq [[label r] [["cover" cover] ["patch 1/2" r1] ["patch 2/2" r2]]]
            (is (some? (:report/closed r))
                (str label " is closed"))
            (is (= :superseded (:report/close-reason r))
                (str label " has :superseded reason"))
            (is (= "<target-bug@test.org>" (target-mid r))
                (str label " is :rel/supersedes -> target-bug"))))
        (finally
          (teardown! ctx))))))

(deftest patch-close-stays-scoped-to-the-patch
  (testing "Applied. in reply to one patch closes only that patch: the
            series-wide close belongs to the cover letter alone, with
            or without a cover in the series."
    (let [{:keys [conn] :as ctx} (setup-db!)]
      (try
        ;; Series WITH a cover letter.
        (store-and-process! conn
                            (mk-email {:mid "<pcs-cov@test.org>"
                                       :subject "[PATCH pcs 0/2] with cover"
                                       :from "user@test.org"
                                       :date #inst "2026-07-01T10:00:00"
                                       :body "Cover letter.\n"})
                            "direct")
        (doseq [i [1 2]]
          (store-and-process! conn
                              (mk-email {:mid (str "<pcs-p" i "@test.org>")
                                         :subject (str "[PATCH pcs " i "/2] step " i)
                                         :from "user@test.org"
                                         :date #inst "2026-07-01T10:01:00"
                                         :in-reply-to "<pcs-cov@test.org>"
                                         :body (str "step " i "\n")})
                              "direct"))
        (store-and-process! conn
                            (mk-email {:mid "<pcs-applied@test.org>"
                                       :subject "Re: [PATCH pcs 1/2] step 1"
                                       :from "admin@test.org"
                                       :date #inst "2026-07-02T09:00:00"
                                       :in-reply-to "<pcs-p1@test.org>"
                                       :body "Applied.\n"})
                            "direct")
        (let [db (d/db conn)]
          (is (some? (:report/closed (get-report db "<pcs-p1@test.org>")))
              "the patch replied to is closed")
          (is (nil? (:report/closed (get-report db "<pcs-p2@test.org>")))
              "its sibling stays open")
          (is (nil? (:report/closed (get-report db "<pcs-cov@test.org>")))
              "the cover stays open"))
        ;; Series WITHOUT a cover letter.
        (doseq [i [1 2]]
          (store-and-process! conn
                              (mk-email {:mid (str "<pns-p" i "@test.org>")
                                         :subject (str "[PATCH pns " i "/2] step " i)
                                         :from "user@test.org"
                                         :date #inst "2026-07-03T10:00:00"
                                         :body (str "step " i "\n")})
                              "direct"))
        (store-and-process! conn
                            (mk-email {:mid "<pns-applied@test.org>"
                                       :subject "Re: [PATCH pns 1/2] step 1"
                                       :from "admin@test.org"
                                       :date #inst "2026-07-04T09:00:00"
                                       :in-reply-to "<pns-p1@test.org>"
                                       :body "Applied.\n"})
                            "direct")
        (let [db (d/db conn)]
          (is (some? (:report/closed (get-report db "<pns-p1@test.org>")))
              "the patch replied to is closed")
          (is (nil? (:report/closed (get-report db "<pns-p2@test.org>")))
              "its sibling stays open even without a cover letter"))
        (finally
          (teardown! ctx))))))

(deftest supersede-reaches-sibling-branch-revision
  (testing "v3 replying to a reviewer's comment (not to v2 directly) still
            closes v2 as :superseded.  Regression: v2 replied straight to
            v1, but the reviewer's comment -- and so v3 -- branched off v1
            on a different reply path that never mentions v2.  Walking only
            the immediate ancestor chain (`nearest-report-eids`) missed this
            still-open sibling; `open-patch-eids-by-sender` closes the gap.
            v2's From is cased differently from v1's and v3's: the
            sender-wide search must match case-insensitively."
    (let [{:keys [conn] :as ctx} (setup-db!)]
      (try
        (store-and-process! conn
                            (mk-email {:mid "<v1@test.org>"
                                       :subject "[PATCH] widget: fix the thing"
                                       :from "user@test.org"
                                       :date #inst "2026-06-08T19:15:00"
                                       :body "Initial patch.\n"})
                            "direct")
        (store-and-process! conn
                            (assoc (mk-email {:mid "<v2@test.org>"
                                              :subject "Re: [PATCH v2] widget: fix the thing"
                                              :from "User@Test.org"
                                              :date #inst "2026-06-12T14:59:00"
                                              :in-reply-to "<v1@test.org>"
                                              :body "Updated version of the patch.\n"})
                                   :email/attachments [{:attachment/filename "0002-fix.patch"}])
                            "direct")
        ;; A reviewer's plain-discussion reply to v1 -- no [PATCH] label,
        ;; no attachment, so it never becomes a report of its own, but it
        ;; still threads (and its mid must be stored for the ancestor walk
        ;; to splice through it).
        (store-and-process! conn
                            (mk-email {:mid "<review@test.org>"
                                       :subject "Re: [PATCH] widget: fix the thing"
                                       :from "reviewer@test.org"
                                       :date #inst "2026-06-15T10:00:00"
                                       :in-reply-to "<v1@test.org>"
                                       :body "Some review comments, no patch attached.\n"})
                            "direct")
        ;; v3 replies to the reviewer's comment, not to v2.
        (store-and-process! conn
                            (assoc (mk-email {:mid "<v3@test.org>"
                                              :subject "Re: [PATCH v3] widget: fix the thing"
                                              :from "user@test.org"
                                              :date #inst "2026-06-17T06:37:00"
                                              :in-reply-to "<review@test.org>"
                                              :body "Third version, addressing review.\n"})
                                   :email/attachments [{:attachment/filename "0003-fix.patch"}])
                            "direct")
        (let [db (d/db conn)
              v1 (get-report db "<v1@test.org>")
              v2 (get-report db "<v2@test.org>")
              v3 (get-report db "<v3@test.org>")]
          (is (some? v3) "v3 report was created")
          (is (some? (:report/closed v1)) "v1 was closed (superseded by v2)")
          (is (some? (:report/closed v2))
              "v2 was closed (superseded by v3) despite not being on v3's reply chain, and its differently-cased From")
          (is (= :superseded (:report/close-reason v2)))
          (is (nil? (:report/closed v3)) "v3 itself stays open"))
        (finally
          (teardown! ctx))))))

(deftest close-command-follows-supersession-chain
  (testing "Applied. in reply to a superseded revision's branch closes
            the live head of the supersession chain, even when that head
            lives on a sibling thread branch never mentioned by the reply."
    (let [{:keys [conn] :as ctx} (setup-db!)]
      (try
        (store-and-process! conn
                            (mk-email {:mid "<sc-v1@test.org>"
                                       :subject "[PATCH] table: speed up align"
                                       :from "user@test.org"
                                       :date #inst "2026-06-20T10:00:00"
                                       :body "Initial patch.\n"})
                            "direct")
        ;; v2 supersedes v1.
        (store-and-process! conn
                            (assoc (mk-email {:mid "<sc-v2@test.org>"
                                              :subject "Re: [PATCH v2] table: speed up align"
                                              :from "user@test.org"
                                              :date #inst "2026-06-21T10:00:00"
                                              :in-reply-to "<sc-v1@test.org>"
                                              :body "Updated patch.\n"})
                                   :email/attachments [{:attachment/filename "0002-align.patch"}])
                            "direct")
        ;; Review comment under v2: the branch the closer will reply to.
        (store-and-process! conn
                            (mk-email {:mid "<sc-review@test.org>"
                                       :subject "Re: [PATCH v2] table: speed up align"
                                       :from "reviewer@test.org"
                                       :date #inst "2026-06-22T10:00:00"
                                       :in-reply-to "<sc-v2@test.org>"
                                       :body "Looks good to me.\n"})
                            "direct")
        ;; v3 posted on its own branch supersedes v2 (sibling-branch
        ;; auto-supersession); the closer's branch never mentions it.
        (store-and-process! conn
                            (assoc (mk-email {:mid "<sc-v3@test.org>"
                                              :subject "Re: [PATCH v3] table: speed up align"
                                              :from "user@test.org"
                                              :date #inst "2026-06-23T10:00:00"
                                              :in-reply-to "<sc-v1@test.org>"
                                              :body "Third version.\n"})
                                   :email/attachments [{:attachment/filename "0003-align.patch"}])
                            "direct")
        ;; The maintainer replies on the review branch: nearest report
        ;; ancestor is v2, closed :superseded by then.
        (store-and-process! conn
                            (mk-email {:mid "<sc-applied@test.org>"
                                       :subject "Re: [PATCH v2] table: speed up align"
                                       :from "admin@test.org"
                                       :date #inst "2026-06-24T10:00:00"
                                       :in-reply-to "<sc-review@test.org>"
                                       :body "Applied, onto main.\n"})
                            "direct")
        (let [db (d/db conn)
              v1 (get-report db "<sc-v1@test.org>")
              v2 (get-report db "<sc-v2@test.org>")
              v3 (get-report db "<sc-v3@test.org>")]
          (is (= :superseded (:report/close-reason v1)) "v1 stays superseded")
          (is (= :superseded (:report/close-reason v2)) "v2 stays superseded")
          (is (some? (:report/closed v3))
              "the open head v3 is closed by the forwarded command")
          (is (= :resolved (:report/close-reason v3)))
          (is (= "admin@test.org" (:report/closed-address v3))))
        (finally
          (teardown! ctx))))))

(deftest supersede-does-not-cross-unrelated-threads
  (testing "Two patches from the same sender with the same (generic,
            recycled) subject, but that never share any common
            ancestor, must not be conflated: same sender is not enough
            -- `open-patch-eids-by-sender` candidates must also pass
            `shares-common-ancestor?`."
    (let [{:keys [conn] :as ctx} (setup-db!)]
      (try
        ;; An unrelated earlier patch, same sender, same recycled
        ;; subject text as the one below -- but a wholly separate topic.
        (store-and-process! conn
                            (mk-email {:mid "<typo-fix-1@test.org>"
                                       :subject "[PATCH] ox-html: fix typo in docstring"
                                       :from "user@test.org"
                                       :date #inst "2026-05-01T09:00:00"
                                       :body "Fix a typo in ox-html's docstring.\n"})
                            "direct")
        ;; A different, unrelated thread by the same sender -- e.g. they
        ;; hit "reply" on the wrong old email to start this new topic.
        (store-and-process! conn
                            (mk-email {:mid "<other-root@test.org>"
                                       :subject "[PATCH] ob-python: unrelated fix"
                                       :from "user@test.org"
                                       :date #inst "2026-05-10T09:00:00"
                                       :body "Some unrelated patch.\n"})
                            "direct")
        ;; "v2" of the *docstring* subject, but threaded under the
        ;; *unrelated* root above -- no ancestor in common with
        ;; <typo-fix-1@test.org>.
        (store-and-process! conn
                            (assoc (mk-email {:mid "<typo-fix-2@test.org>"
                                              :subject "Re: [PATCH v2] ox-html: fix typo in docstring"
                                              :from "user@test.org"
                                              :date #inst "2026-05-10T10:00:00"
                                              :in-reply-to "<other-root@test.org>"
                                              :body "A second, unrelated typo fix.\n"})
                                   :email/attachments [{:attachment/filename "0002-fix.patch"}])
                            "direct")
        (let [db     (d/db conn)
              typo1  (get-report db "<typo-fix-1@test.org>")
              other  (get-report db "<other-root@test.org>")
              typo2  (get-report db "<typo-fix-2@test.org>")]
          (is (some? typo2) "typo-fix-2 report was created")
          (is (nil? (:report/closed typo1))
              "typo-fix-1 stays open: same sender/subject but no common ancestor with typo-fix-2")
          (is (nil? (:report/closed other))
              "other-root stays open: different subject entirely"))
        (finally
          (teardown! ctx))))))

(deftest version-supersede-does-not-cross-series-siblings
  (testing "Two DIFFERENT patches in the same versioned series must not
            supersede each other just because they share a version and a
            colon-topic prefix (e.g. both '[PATCH vN k/m] ox-texinfo: ...'
            parse topic 'ox-texinfo').  Auto-supersession must key on the
            full normalized content subject, not the module prefix."
    (let [{:keys [conn] :as ctx} (setup-db!)]
      (try
        (store-and-process! conn
                            (mk-email {:mid "<cover@test.org>"
                                       :subject "[PATCH] ox-texinfo series"
                                       :from "user@test.org"
                                       :date #inst "2026-01-01T09:00:00"
                                       :body "Cover letter.\n"})
                            "direct")
        ;; Two distinct v1 patches sharing the colon-topic "ox-texinfo".
        (store-and-process! conn
                            (mk-email {:mid "<a1@test.org>"
                                       :subject "[PATCH v1 1/2] ox-texinfo: Add function for kbd macro"
                                       :from "user@test.org"
                                       :date #inst "2026-01-01T09:01:00"
                                       :in-reply-to "<cover@test.org>"
                                       :body "Patch A, v1.\n"})
                            "direct")
        (store-and-process! conn
                            (mk-email {:mid "<b1@test.org>"
                                       :subject "[PATCH v1 2/2] ox-texinfo: Define definition commands"
                                       :from "user@test.org"
                                       :date #inst "2026-01-01T09:02:00"
                                       :in-reply-to "<cover@test.org>"
                                       :body "Patch B, v1.\n"})
                            "direct")
        ;; Only A is resent as v2 -- B's v1 (different content, same topic
        ;; prefix and same version family) must survive untouched.
        (store-and-process! conn
                            (mk-email {:mid "<a2@test.org>"
                                       :subject "[PATCH v2 1/2] ox-texinfo: Add function for kbd macro"
                                       :from "user@test.org"
                                       :date #inst "2026-01-05T09:00:00"
                                       :in-reply-to "<cover@test.org>"
                                       :body "Patch A, v2.\n"})
                            "direct")
        (let [db (d/db conn)
              a1 (get-report db "<a1@test.org>")
              b1 (get-report db "<b1@test.org>")]
          (is (some? (:report/closed a1)) "A's v1 was superseded by A's v2 (same content)")
          (is (nil? (:report/closed b1))
              "B's v1 stays open: different content title, despite shared 'ox-texinfo' topic and matching version family"))
        ;; B is now resent as v2 too -- its v1 must close this time.
        (store-and-process! conn
                            (mk-email {:mid "<b2@test.org>"
                                       :subject "[PATCH v2 2/2] ox-texinfo: Define definition commands"
                                       :from "user@test.org"
                                       :date #inst "2026-01-06T09:00:00"
                                       :in-reply-to "<cover@test.org>"
                                       :body "Patch B, v2.\n"})
                            "direct")
        (let [db (d/db conn)
              b1 (get-report db "<b1@test.org>")]
          (is (some? (:report/closed b1)) "B's v1 was superseded by B's v2 (same content)"))
        (finally
          (teardown! ctx))))))

(defn- fp-attachment
  "A `git format-patch` attachment map with FILENAME and an internal
  Subject: line, so build-patch-entities stores :patch/filename +
  :patch/subject."
  [filename internal-subject]
  {:attachment/filename filename
   :attachment/data
   (str "From " (apply str (repeat 40 "0")) " Mon Sep 17 00:00:00 2001\n"
        "From: User <user@test.org>\n"
        "Subject: " internal-subject "\n"
        "\n"
        "diff --git a/x.el b/x.el\n--- a/x.el\n+++ b/x.el\n@@ -1 +1 @@\n-a\n+b\n")})

(deftest supersede-vetoed-when-patch-content-differs
  (testing "Two DIFFERENT patches from the same sender that share the
            email (thread) subject and a common ancestor must NOT
            supersede each other -- the attached patch's filename /
            internal Subject reveals they are distinct patches (real
            case: ob-screen 'respect custom screen location' vs 'support
            :var header parameter').  A genuine re-send of the SAME patch
            (matching filename) still supersedes."
    (let [{:keys [conn] :as ctx} (setup-db!)]
      (try
        ;; A: an open patch under a shared thread subject.
        (store-and-process! conn
                            (assoc (mk-email {:mid "<a@test.org>"
                                              :subject "[PATCH] ob-screen: babel improvements"
                                              :from "user@test.org"
                                              :date #inst "2023-03-19T00:00:00"
                                              :body "Patch A.\n"})
                                   :email/attachments
                                   [(fp-attachment "0001-ob-screen-respect-custom-screen-location.patch"
                                                   "[PATCH] ob-screen.el: respect custom screen location")])
                            "direct")
        ;; A reviewer reply (no patch) -- gives a cousin branch off A.
        (store-and-process! conn
                            (mk-email {:mid "<review@test.org>"
                                       :subject "Re: [PATCH] ob-screen: babel improvements"
                                       :from "reviewer@test.org"
                                       :date #inst "2023-03-20T00:00:00"
                                       :in-reply-to "<a@test.org>"
                                       :body "Looks interesting.\n"})
                            "direct")
        ;; B: a DIFFERENT patch, same thread subject, cousin branch.
        (store-and-process! conn
                            (assoc (mk-email {:mid "<b@test.org>"
                                              :subject "Re: [PATCH] ob-screen: babel improvements"
                                              :from "user@test.org"
                                              :date #inst "2025-07-21T00:00:00"
                                              :in-reply-to "<review@test.org>"
                                              :body "Patch B, unrelated change.\n"})
                                   :email/attachments
                                   [(fp-attachment "0001-ob-screen-support-var-header-parameter.patch"
                                                   "[PATCH] ob-screen.el: support :var header parameter")])
                            "direct")
        (let [db (d/db conn)
              a  (get-report db "<a@test.org>")]
          (is (nil? (:report/closed a))
              "A stays OPEN: B is a different patch (distinct filename/Subject) despite the shared thread subject"))
        ;; C: a genuine re-send of the SAME patch as A -- must supersede A.
        (store-and-process! conn
                            (assoc (mk-email {:mid "<c@test.org>"
                                              :subject "Re: [PATCH] ob-screen: babel improvements"
                                              :from "user@test.org"
                                              :date #inst "2025-08-01T00:00:00"
                                              :in-reply-to "<review@test.org>"
                                              :body "Patch A, resent.\n"})
                                   :email/attachments
                                   [(fp-attachment "0001-ob-screen-respect-custom-screen-location.patch"
                                                   "[PATCH] ob-screen.el: respect custom screen location")])
                            "direct")
        (let [db (d/db conn)
              a  (get-report db "<a@test.org>")]
          (is (some? (:report/closed a))
              "A is now closed: C carries the SAME patch (matching filename/Subject), a real re-send"))
        (finally
          (teardown! ctx))))))

(defn- fp-inline-body
  "An email body carrying an inline `git format-patch`, so
  build-patch-entities stores an \"inline.patch\" entry whose parsed
  :patch/subject is INTERNAL-SUBJECT."
  [internal-subject]
  (str "Hi,\n\nPatch below.\n\n"
       "From " (apply str (repeat 40 "0")) " Mon Sep 17 00:00:00 2001\n"
       "From: User <user@test.org>\n"
       "Subject: " internal-subject "\n"
       "\n"
       "diff --git a/x.el b/x.el\n--- a/x.el\n+++ b/x.el\n@@ -1 +1 @@\n-a\n+b\n"))

(deftest supersede-vetoed-for-inline-patches-too
  (testing "The content veto also protects inline-patch reports: the
            generic \"inline.patch\" filename carries no signal, but the
            parsed internal Subject does, so a reply attaching a
            DIFFERENT patch must not supersede an inline-patch original
            under the same thread subject -- while a re-send of the same
            patch (as attachment) still does."
    (let [{:keys [conn] :as ctx} (setup-db!)]
      (try
        ;; A: original submission, patch inline in the body only.
        (store-and-process! conn
                            (mk-email {:mid "<a@test.org>"
                                       :subject "[PATCH] tools: assorted improvements"
                                       :from "user@test.org"
                                       :date #inst "2026-01-05T00:00:00"
                                       :body (fp-inline-body "[PATCH] tools: add frobnicator")})
                            "direct")
        ;; B: DIFFERENT patch attached, same thread subject.
        (store-and-process! conn
                            (assoc (mk-email {:mid "<b@test.org>"
                                              :subject "Re: [PATCH] tools: assorted improvements"
                                              :from "user@test.org"
                                              :date #inst "2026-01-06T00:00:00"
                                              :in-reply-to "<a@test.org>"
                                              :body "Here is another one.\n"})
                                   :email/attachments
                                   [(fp-attachment "0001-tools-rewrite-defrobulator.patch"
                                                   "[PATCH] tools: rewrite defrobulator")])
                            "direct")
        (let [db (d/db conn)
              a  (get-report db "<a@test.org>")]
          (is (nil? (:report/closed a))
              "A stays OPEN: its inline internal Subject differs from B's patch"))
        ;; C: the SAME patch as A's inline one, re-sent as attachment.
        (store-and-process! conn
                            (assoc (mk-email {:mid "<c@test.org>"
                                              :subject "Re: [PATCH] tools: assorted improvements"
                                              :from "user@test.org"
                                              :date #inst "2026-01-07T00:00:00"
                                              :in-reply-to "<a@test.org>"
                                              :body "Rebased.\n"})
                                   :email/attachments
                                   [(fp-attachment "0001-tools-add-frobnicator.patch"
                                                   "[PATCH] tools: add frobnicator")])
                            "direct")
        (let [db (d/db conn)
              a  (get-report db "<a@test.org>")]
          (is (some? (:report/closed a))
              "A closed: C carries the same patch as A's inline one"))
        (finally
          (teardown! ctx))))))

(deftest normalize-subject-widening
  (testing "parenthesized version markers and punctuation don't split
            otherwise-identical subjects (real corpus cases), but
            distinct wording still does"
    (let [norm #'digest/normalize-subject]
      (are [a b] (= (norm a) (norm b))
        "Re: [PATCH] (v3) New LaTeX code export option: engraved"
        "[PATCH] New LaTeX code export option: engraved"
        "[PATCH v1] org-agenda-clock-goto: Jump to closest entry and respect, filtering"
        "[PATCH v2] org-agenda-clock-goto: Jump to closest entry and respect filtering"
        "[PATCH] ox-md.el export code blocks using grave accents."
        "Re: [PATCH] ox-md.el export code blocks using grave accents"
        "Re: [PATCH] org-protocol: decode \"+\" in query part as space (v2)"
        "[PATCH] org-protocol: decode \"+\" in query part as space")
      (are [a b] (not= (norm a) (norm b))
        "[PATCH] Speed up tangling" "[PATCH] Improve tangling"
        ;; parenthesized text that is NOT a version marker is kept
        "add tests for ob-haskell (ghci)" "add tests for ob-haskell"
        ;; bare numbers are significant (series positions, counts)
        "[PATCH] Fix part 2" "[PATCH] Fix part 3")
      (is (nil? (norm "[PATCH]"))
          "a subject with nothing but tags normalizes to nil, never to a matchable empty string"))))

(deftest supersede-tolerates-version-marker-and-punctuation
  (testing "an unnumbered re-send whose subject differs only by a
            parenthesized version marker and punctuation still
            supersedes the original (real cases: '(v3) New LaTeX code
            export option' / 'respect, filtering')"
    (let [{:keys [conn] :as ctx} (setup-db!)]
      (try
        (store-and-process! conn
                            (mk-email {:mid "<v1@test.org>"
                                       :subject "[PATCH] widget: fix the thing, properly"
                                       :from "user@test.org"
                                       :date #inst "2026-06-08T19:15:00"
                                       :body "Initial patch.\n"})
                            "direct")
        (store-and-process! conn
                            (assoc (mk-email {:mid "<v2@test.org>"
                                              :subject "Re: [PATCH] (v2) widget: fix the thing properly"
                                              :from "user@test.org"
                                              :date #inst "2026-06-12T14:59:00"
                                              :in-reply-to "<v1@test.org>"
                                              :body "Updated version of the patch.\n"})
                                   :email/attachments [{:attachment/filename "0001-fix.patch"}])
                            "direct")
        (let [db (d/db conn)
              v1 (get-report db "<v1@test.org>")
              v2 (get-report db "<v2@test.org>")]
          (is (some? v2) "v2 report was created")
          (is (some? (:report/closed v1))
              "v1 closed despite the (v2) marker and comma in one subject")
          (is (= :superseded (:report/close-reason v1)))
          (is (nil? (:report/closed v2)) "v2 itself stays open"))
        (finally
          (teardown! ctx))))))

(deftest supersede-bare-patch-subject-falls-back-to-idents
  (testing "a bare '[PATCH]' subject normalizes to nil, so it can't
            subject-match anything (no more \"\" == \"\" collisions);
            instead, matching patch identifiers on both sides stand in
            for the subject (real case: 87fstreec8, tecosaur's
            proportional image widths patch resent as 'Re: [PATCH]')"
    (let [{:keys [conn] :as ctx} (setup-db!)]
      (try
        (store-and-process! conn
                            (assoc (mk-email {:mid "<a@test.org>"
                                              :subject "[PATCH]"
                                              :from "user@test.org"
                                              :date #inst "2021-05-01T00:00:00"
                                              :body "Patch A.\n"})
                                   :email/attachments
                                   [(fp-attachment "0001-org-Display-proportional-image-widths.patch"
                                                   "[PATCH] org: Display proportional image widths")])
                            "direct")
        ;; B: also subject-less, direct reply, but a DIFFERENT patch.
        (store-and-process! conn
                            (assoc (mk-email {:mid "<b@test.org>"
                                              :subject "Re: [PATCH]"
                                              :from "user@test.org"
                                              :date #inst "2021-05-02T00:00:00"
                                              :in-reply-to "<a@test.org>"
                                              :body "Patch B, unrelated.\n"})
                                   :email/attachments
                                   [(fp-attachment "0001-ox-html.el-remove-CDATA-strings.patch"
                                                   "[PATCH] ox-html.el: remove CDATA strings")])
                            "direct")
        (let [db (d/db conn)
              a  (get-report db "<a@test.org>")]
          (is (nil? (:report/closed a))
              "A stays OPEN: no subject signal and B's idents differ"))
        ;; C: subject-less re-send of the SAME patch -- idents stand in.
        (store-and-process! conn
                            (assoc (mk-email {:mid "<c@test.org>"
                                              :subject "Re: [PATCH]"
                                              :from "user@test.org"
                                              :date #inst "2021-05-03T00:00:00"
                                              :in-reply-to "<a@test.org>"
                                              :body "Patch A, updated.\n"})
                                   :email/attachments
                                   [(fp-attachment "0001-org-Display-proportional-image-widths.patch"
                                                   "[PATCH] org: Display proportional image widths")])
                            "direct")
        (let [db (d/db conn)
              a  (get-report db "<a@test.org>")]
          (is (some? (:report/closed a))
              "A closed: C carries the same patch, idents replace the missing subject")
          (is (= :superseded (:report/close-reason a))))
        (finally
          (teardown! ctx))))))

(deftest stale-old-version-does-not-close-newer
  (testing "A re-ingested old v2 (cross-post, resend, out-of-order
            ingestion) must not close the live v3: the version-order
            guard spares candidates newer than the new patch."
    (let [{:keys [conn] :as ctx} (setup-db!)]
      (try
        (store-and-process! conn
                            (mk-email {:mid "<sv-v1@test.org>"
                                       :subject "[PATCH] widget: fix the frobnicator"
                                       :from "user@test.org"
                                       :date #inst "2026-06-01T10:00:00"
                                       :body "Initial patch.\n"})
                            "direct")
        (store-and-process! conn
                            (assoc (mk-email {:mid "<sv-v2@test.org>"
                                              :subject "Re: [PATCH v2] widget: fix the frobnicator"
                                              :from "user@test.org"
                                              :date #inst "2026-06-02T10:00:00"
                                              :in-reply-to "<sv-v1@test.org>"
                                              :body "Second version.\n"})
                                   :email/attachments [{:attachment/filename "0002-fix.patch"}])
                            "direct")
        (store-and-process! conn
                            (assoc (mk-email {:mid "<sv-v3@test.org>"
                                              :subject "Re: [PATCH v3] widget: fix the frobnicator"
                                              :from "user@test.org"
                                              :date #inst "2026-06-03T10:00:00"
                                              :in-reply-to "<sv-v2@test.org>"
                                              :body "Third version.\n"})
                                   :email/attachments [{:attachment/filename "0003-fix.patch"}])
                            "direct")
        ;; A copy of v2 arrives late (new mid, same subject and version),
        ;; threaded under v1 -- a cross-post or resend delivered out of
        ;; order.
        (store-and-process! conn
                            (assoc (mk-email {:mid "<sv-v2-copy@test.org>"
                                              :subject "Re: [PATCH v2] widget: fix the frobnicator"
                                              :from "user@test.org"
                                              :date #inst "2026-06-02T11:00:00"
                                              :in-reply-to "<sv-v1@test.org>"
                                              :body "Second version (copy).\n"})
                                   :email/attachments [{:attachment/filename "0002-fix.patch"}])
                            "direct")
        (let [db (d/db conn)
              v2 (get-report db "<sv-v2@test.org>")
              v3 (get-report db "<sv-v3@test.org>")]
          (is (some? (get-report db "<sv-v2-copy@test.org>"))
              "the re-ingested v2 copy still creates its own report")
          (is (= :superseded (:report/close-reason v2)) "v2 stays superseded by v3")
          (is (nil? (:report/closed v3))
              "the live v3 must NOT be closed by the re-ingested old v2"))
        (finally
          (teardown! ctx))))))

(deftest supersede-reaches-sender-patches-without-nearest-report
  (testing "v1 posted in reply to a non-report mail is still superseded
            by a v2 posted on another branch of the same thread, even
            though no thread ancestor of v2 is a report (`nearest-eids`
            is empty): the sender-wide candidate pool must not be gated
            on nearest thread reports."
    (let [{:keys [conn] :as ctx} (setup-db!)]
      (try
        ;; A plain discussion mail: stored, but no report.
        (store-and-process! conn
                            (mk-email {:mid "<nn-root@test.org>"
                                       :subject "Some discussion"
                                       :from "someone@test.org"
                                       :date #inst "2026-07-01T10:00:00"
                                       :body "Just talking.\n"})
                            "direct")
        ;; v1 posted as a reply to the discussion.
        (store-and-process! conn
                            (mk-email {:mid "<nn-v1@test.org>"
                                       :subject "[PATCH] widget: fix frob"
                                       :from "user@test.org"
                                       :date #inst "2026-07-02T10:00:00"
                                       :in-reply-to "<nn-root@test.org>"
                                       :body "Initial patch.\n"})
                            "direct")
        ;; Another non-report reply on a sibling branch.
        (store-and-process! conn
                            (mk-email {:mid "<nn-branch@test.org>"
                                       :subject "Re: Some discussion"
                                       :from "reviewer@test.org"
                                       :date #inst "2026-07-03T10:00:00"
                                       :in-reply-to "<nn-root@test.org>"
                                       :body "Interesting.\n"})
                            "direct")
        ;; v2 on that sibling branch: none of its thread ancestors is a
        ;; report, but v1 shares the thread root with it.
        (store-and-process! conn
                            (assoc (mk-email {:mid "<nn-v2@test.org>"
                                              :subject "Re: [PATCH v2] widget: fix frob"
                                              :from "user@test.org"
                                              :date #inst "2026-07-04T10:00:00"
                                              :in-reply-to "<nn-branch@test.org>"
                                              :body "Second version.\n"})
                                   :email/attachments [{:attachment/filename "0002-frob.patch"}])
                            "direct")
        (let [db (d/db conn)
              v1 (get-report db "<nn-v1@test.org>")
              v2 (get-report db "<nn-v2@test.org>")]
          (is (some? v2) "v2 report was created")
          (is (some? (:report/closed v1))
              "v1 closed despite no report among v2's thread ancestors")
          (is (= :superseded (:report/close-reason v1)))
          (is (nil? (:report/closed v2)) "v2 stays open"))
        (finally
          (teardown! ctx))))))

(deftest topic-less-series-do-not-conflate
  (testing "Two topic-less series (no bracket topic, no colon topic)
            from the same sender on unrelated threads stay distinct,
            and the second cover letter must not overwrite the first
            series' cover: without a topic there is no safe fallback
            key, so threading is the only grouping mechanism."
    (let [{:keys [conn] :as ctx} (setup-db!)]
      (try
        ;; March thread: cover + one patch.
        (store-and-process! conn
                            (mk-email {:mid "<tl-cover-a@test.org>"
                                       :subject "[PATCH 0/2] Adding more tests"
                                       :from "user@test.org"
                                       :date #inst "2026-03-01T10:00:00"
                                       :body "Cover letter A.\n"})
                            "direct")
        (store-and-process! conn
                            (mk-email {:mid "<tl-a1@test.org>"
                                       :subject "[PATCH 1/2] Add tests"
                                       :from "user@test.org"
                                       :date #inst "2026-03-01T10:01:00"
                                       :in-reply-to "<tl-cover-a@test.org>"
                                       :body "Patch A1.\n"})
                            "direct")
        ;; June thread: unrelated cover + patch, same sender, same total.
        (store-and-process! conn
                            (mk-email {:mid "<tl-cover-b@test.org>"
                                       :subject "[PATCH 0/2] Removing old cruft"
                                       :from "user@test.org"
                                       :date #inst "2026-06-01T10:00:00"
                                       :body "Cover letter B.\n"})
                            "direct")
        (store-and-process! conn
                            (mk-email {:mid "<tl-b1@test.org>"
                                       :subject "[PATCH 1/2] Remove cruft"
                                       :from "user@test.org"
                                       :date #inst "2026-06-01T10:01:00"
                                       :in-reply-to "<tl-cover-b@test.org>"
                                       :body "Patch B1.\n"})
                            "direct")
        (let [db (d/db conn)
              a1 (get-report db "<tl-a1@test.org>")
              b1 (get-report db "<tl-b1@test.org>")
              series-a (:report/series a1)
              series-b (:report/series b1)]
          (is (some? series-a) "A1 joined a series")
          (is (some? series-b) "B1 joined a series")
          (is (not= (:series/id series-a) (:series/id series-b))
              "the two topic-less threads must not share a series")
          (is (= "<tl-cover-a@test.org>"
                 (get-in series-a [:series/cover-letter :email/message-id]))
              "series A keeps its own cover letter")
          (is (= "<tl-cover-b@test.org>"
                 (get-in series-b [:series/cover-letter :email/message-id]))
              "series B's cover letter did not overwrite series A's"))
        (finally
          (teardown! ctx))))))

;; ---------------------------------------------------------------------------
;; report-entity :report/has-ics is scoped to announcements
;; ---------------------------------------------------------------------------

(deftest report-entity-has-ics-scoped-to-announcements
  (let [email {:email/attachments [{:attachment/filename     "invite.ics"
                                    :attachment/content-type "text/calendar"}]
               :email/author-address "alice@test.org"}
        has-ics (fn [rtype]
                  (:report/has-ics
                   (digest/report-entity 1 "<m@test.org>" {:type rtype} nil email nil)))]
    (testing "announcement carrying an .ics is flagged"
      (is (true? (has-ics :announcement))))
    (testing "other types are never flagged, even with an .ics attachment"
      (is (false? (has-ics :bug)))
      (is (false? (has-ics :patch))))))

;; ---------------------------------------------------------------------------
;; report-entity stores :report/patches at creation
;; ---------------------------------------------------------------------------

(def ^:private format-patch-text
  (str "From 0123456789abcdef0123456789abcdef01234567 Mon Sep 17 00:00:00 2001\n"
       "From: Alice <alice@test.org>\n"
       "Date: Thu, 1 May 2026 10:00:00 +0000\n"
       "Subject: [PATCH] Fix the parser\n"
       "\n"
       "---\n"
       "diff --git a/parser.el b/parser.el\n"))

(deftest report-entity-stores-patches-at-creation
  (testing "an email with a .patch attachment yields :report/patches"
    (let [email {:email/attachments [{:attachment/filename "0001-fix.patch"
                                      :attachment/content-type "text/x-diff"
                                      :attachment/data format-patch-text}]
                 :email/author-address "alice@test.org"}
          entity (digest/report-entity 1 "<m@test.org>" {:type :patch} nil email nil)
          patches (:report/patches entity)]
      (is (= 1 (count patches)))
      (is (= "0001-fix.patch" (:patch/filename (first patches))))
      (is (= :attachment (:patch/source (first patches))))))
  (testing "an email without patch content has no :report/patches key"
    (let [entity (digest/report-entity 1 "<m@test.org>" {:type :bug} nil
                                       {:email/author-address "alice@test.org"
                                        :email/body-text "it crashes\n"}
                                       nil)]
      (is (not (contains? entity :report/patches))))))

;; ---------------------------------------------------------------------------
;; Pending emails surface their patches at creation, without duplication
;; on the TTL-flush retry (regression: patches used to wait on Phase 4,
;; which pending emails skip)
;; ---------------------------------------------------------------------------

(deftest pending-patch-stored-at-creation
  (testing "A [PATCH] reply whose parent is missing gets its patches immediately."
    (let [{:keys [conn] :as ctx} (setup-db!)]
      (try
        (store-and-process!
         conn
         (assoc (mk-email {:mid "<pend-patch@test.org>"
                           :subject "[PATCH] Fix the parser"
                           :from "user@test.org"
                           :date #inst "2026-05-01T10:00:00"
                           :in-reply-to "<never-ingested@test.org>"
                           :body "Here is the fix.\n"})
                :email/attachments [{:attachment/filename "0001-fix.patch"
                                     :attachment/content-type "text/x-diff"
                                     :attachment/data format-patch-text}])
         "direct")
        (let [db (d/db conn)
              r  (get-report db "<pend-patch@test.org>")]
          (is (true? (pending? db "<pend-patch@test.org>"))
              "Reply should be pending: its parent was never ingested")
          (is (= ["0001-fix.patch"] (mapv :patch/filename (:report/patches r)))
              "Patches should be stored at creation despite the pending flag"))

        ;; TTL-flush retries the pending email; Phase 4 must not add
        ;; duplicate patch components.
        (digest/flush-stale-pending! conn source-map sources 0)
        (let [db (d/db conn)
              r  (get-report db "<pend-patch@test.org>")]
          (is (false? (pending? db "<pend-patch@test.org>"))
              "Flush should clear the pending flag")
          (is (= ["0001-fix.patch"] (mapv :patch/filename (:report/patches r)))
              "Flush retry must not duplicate the stored patches"))
        (finally
          (teardown! ctx))))))

(deftest trailer-collection
  (testing "Git person trailers in replies are collected on patch reports."
    (let [{:keys [conn] :as ctx} (setup-db!)]
      (try
        ;; A standalone bug: trailers must never land on non-patch reports.
        (store-and-process! conn
                            (mk-email {:mid "<tr-bug@test.org>"
                                       :subject "[BUG] something"
                                       :from "user@test.org"
                                       :date #inst "2026-06-01T09:00:00"
                                       :body "it is broken\n"})
                            "direct")
        ;; Cover letter (0/2) + 2 patches.  The patch emails carry their
        ;; own Signed-off-by, which must NOT leak onto the cover.
        (store-and-process! conn
                            (mk-email {:mid "<tr-cov@test.org>"
                                       :subject "[PATCH tr 0/2] Refactor Y"
                                       :from "user@test.org"
                                       :date #inst "2026-06-01T10:00:00"
                                       :body "Series intro.\n"})
                            "direct")
        (doseq [i [1 2]]
          (store-and-process! conn
                              (mk-email {:mid (str "<tr-p" i "@test.org>")
                                         :subject (str "[PATCH tr " i "/2] step " i)
                                         :from "user@test.org"
                                         :date #inst "2026-06-01T10:01:00"
                                         :in-reply-to "<tr-cov@test.org>"
                                         :body (str "step " i "\n\n"
                                                    "Signed-off-by: User <user@test.org>\n"
                                                    "diff --git a/y.clj b/y.clj\n"
                                                    "--- a/y.clj\n+++ b/y.clj\n"
                                                    "@@ -1,1 +1,1 @@\n-a\n+b\n")})
                              "direct"))
        ;; Review of patch 1/2 only: trailer stays on that patch.
        (store-and-process! conn
                            (mk-email {:mid "<tr-rev1@test.org>"
                                       :subject "Re: [PATCH tr 1/2] step 1"
                                       :from "rev@test.org"
                                       :date #inst "2026-06-02T09:00:00"
                                       :in-reply-to "<tr-p1@test.org>"
                                       :body (str "Nice.\n\n"
                                                  "> Signed-off-by: User <user@test.org>\n\n"
                                                  "Reviewed-by: Rev One <rev@test.org>\n")})
                            "direct")
        ;; Ack on the cover: broadcast to every patch of the series.
        (store-and-process! conn
                            (mk-email {:mid "<tr-rev2@test.org>"
                                       :subject "Re: [PATCH tr 0/2] Refactor Y"
                                       :from "admin@test.org"
                                       :date #inst "2026-06-02T10:00:00"
                                       :in-reply-to "<tr-cov@test.org>"
                                       :body "Acked-by: Admin <admin@test.org>\n"})
                            "direct")
        ;; Trailer on the bug report: ignored (non-patch).
        (store-and-process! conn
                            (mk-email {:mid "<tr-rev3@test.org>"
                                       :subject "Re: [BUG] something"
                                       :from "rev@test.org"
                                       :date #inst "2026-06-02T11:00:00"
                                       :in-reply-to "<tr-bug@test.org>"
                                       :body "Reviewed-by: Rev One <rev@test.org>\n"})
                            "direct")

        (let [db    (d/db conn)
              bug   (get-report db "<tr-bug@test.org>")
              cover (get-report db "<tr-cov@test.org>")
              p1    (get-report db "<tr-p1@test.org>")
              p2    (get-report db "<tr-p2@test.org>")
              trailers #(set (:report/trailers %))]
          (testing "a review of one patch stays on that patch"
            (is (contains? (trailers p1) "Reviewed-by: Rev One <rev@test.org>"))
            (is (not (contains? (trailers p2) "Reviewed-by: Rev One <rev@test.org>"))))
          (testing "a trailer on the cover broadcasts to the series"
            (is (contains? (trailers cover) "Acked-by: Admin <admin@test.org>"))
            (is (contains? (trailers p1) "Acked-by: Admin <admin@test.org>"))
            (is (contains? (trailers p2) "Acked-by: Admin <admin@test.org>")))
          (testing "patch emails do not leak their Signed-off-by onto parents"
            (is (not-any? #(str/starts-with? % "Signed-off-by:") (trailers cover))))
          (testing "quoted trailers in reviews are not collected"
            (is (not-any? #(str/starts-with? % "Signed-off-by:") (trailers p1))))
          (testing "non-patch reports collect nothing"
            (is (empty? (trailers bug)))))
        (finally
          (teardown! ctx))))))

(deftest trailer-collection-edges
  (testing "Standalone patch (no series) and pending-reply rescue."
    (let [{:keys [conn] :as ctx} (setup-db!)]
      (try
        ;; The review arrives BEFORE its patch: flagged pending, then
        ;; rescued by retry-pending-in-shared-thread! when the patch
        ;; shows up.
        (store-and-process! conn
                            (mk-email {:mid "<te-rev@test.org>"
                                       :subject "Re: [PATCH] solo fix"
                                       :from "rev@test.org"
                                       :date #inst "2026-06-02T09:00:00"
                                       :in-reply-to "<te-p@test.org>"
                                       :body "Reviewed-by: Rev One <rev@test.org>\n"})
                            "direct")
        (is (pending? (d/db conn) "<te-rev@test.org>")
            "review of an unknown patch is deferred")
        (store-and-process! conn
                            (mk-email {:mid "<te-p@test.org>"
                                       :subject "[PATCH] solo fix"
                                       :from "user@test.org"
                                       :date #inst "2026-06-01T10:00:00"
                                       :body (str "fix\n\n"
                                                  "diff --git a/x b/x\n"
                                                  "--- a/x\n+++ b/x\n"
                                                  "@@ -1,1 +1,1 @@\n-a\n+b\n")})
                            "direct")
        (is (= #{"Reviewed-by: Rev One <rev@test.org>"}
               (set (:report/trailers (get-report (d/db conn) "<te-p@test.org>"))))
            "rescued review lands on the standalone patch (no cover to broadcast)")
        (finally
          (teardown! ctx))))))

;; ---------------------------------------------------------------------------
;; Applying a patch supersedes its stale upthread revisions
;; ---------------------------------------------------------------------------

(deftest not-closed-reopens-what-the-closure-propagated
  (testing "Applying a patch supersedes the still-open revisions upthread
            (the cross-sender case arrival-time auto-supersession misses);
            Not closed. then reopens the bug it resolved and the revision
            it retired, unless another email closed them since."
    (let [{:keys [conn] :as ctx} (setup-db!)
          process! #(store-and-process! conn % "direct")
          report   #(get-report (d/db conn) %)
          ;; Message-id of the closing email (pulled as a bare ref).
          closer   #(some->> (report %) :report/closed :db/id
                             (d/pull (d/db conn) [:email/message-id])
                             :email/message-id)]
      (try
        (process! (mk-email {:mid "<un-bug@test.org>"
                             :subject "[BUG] widget breaks"
                             :from "user@test.org"
                             :date #inst "2026-07-01T09:00:00"
                             :body "It breaks.\n"}))
        (process! (mk-email {:mid "<un-v1@test.org>"
                             :subject "[PATCH] widget: fix the thing"
                             :from "user@test.org"
                             :date #inst "2026-07-01T10:00:00"
                             :in-reply-to "<un-bug@test.org>"
                             :body "Initial patch.\n"}))
        (process! (assoc (mk-email {:mid "<un-v2@test.org>"
                                    :subject "Re: [PATCH] widget: improved fix"
                                    :from "maint@test.org"
                                    :date #inst "2026-07-02T10:00:00"
                                    :in-reply-to "<un-v1@test.org>"
                                    :refs ["<un-bug@test.org>" "<un-v1@test.org>"]
                                    :body "Improved version attached.\n"})
                         :email/attachments
                         [{:attachment/filename "0001-improved.patch"}]))
        (is (nil? (:report/closed (report "<un-v1@test.org>")))
            "v1 still open after the cross-sender v2 arrives")
        (process! (mk-email {:mid "<un-applied@test.org>"
                             :subject "Re: [PATCH] widget: improved fix"
                             :from "admin@test.org"
                             :date #inst "2026-07-03T09:00:00"
                             :in-reply-to "<un-v2@test.org>"
                             :refs ["<un-bug@test.org>" "<un-v1@test.org>" "<un-v2@test.org>"]
                             :body "Applied.\n"}))
        (testing "the application closed the bug and retired v1"
          (is (= :resolved (:report/close-reason (report "<un-v2@test.org>"))))
          (is (= :resolved (:report/close-reason (report "<un-bug@test.org>"))))
          (is (= "<un-applied@test.org>" (closer "<un-bug@test.org>")))
          (is (= :superseded (:report/close-reason (report "<un-v1@test.org>"))))
          (is (= "<un-v2@test.org>"
                 (:report/message-id (superseded-by-target (report "<un-v1@test.org>"))))))
        (process! (mk-email {:mid "<un-undo-1@test.org>"
                             :subject "Re: [PATCH] widget: improved fix"
                             :from "admin@test.org"
                             :date #inst "2026-07-03T10:00:00"
                             :in-reply-to "<un-v2@test.org>"
                             :refs ["<un-bug@test.org>" "<un-v1@test.org>" "<un-v2@test.org>"]
                             :body "Not closed.\n"}))
        (testing "Not closed. reopens the patch, the bug and the retired revision"
          (is (nil? (:report/closed (report "<un-v2@test.org>"))))
          (is (nil? (:report/closed (report "<un-bug@test.org>"))))
          (is (nil? (:report/closed (report "<un-v1@test.org>"))))
          (is (nil? (superseded-by-target (report "<un-v1@test.org>")))
              "the supersession the application posed is retracted"))
        ;; The reporter closes the bug by hand, then v2 is applied again.
        (process! (mk-email {:mid "<un-by-hand@test.org>"
                             :subject "Re: [BUG] widget breaks"
                             :from "user@test.org"
                             :date #inst "2026-07-04T09:00:00"
                             :in-reply-to "<un-bug@test.org>"
                             :body "Closed.\n"}))
        (process! (mk-email {:mid "<un-applied-2@test.org>"
                             :subject "Re: [PATCH] widget: improved fix"
                             :from "admin@test.org"
                             :date #inst "2026-07-05T09:00:00"
                             :in-reply-to "<un-v2@test.org>"
                             :refs ["<un-bug@test.org>" "<un-v1@test.org>" "<un-v2@test.org>"]
                             :body "Applied.\n"}))
        (is (= "<un-by-hand@test.org>" (closer "<un-bug@test.org>"))
            "setup: the bug keeps its own closure")
        (is (= :superseded (:report/close-reason (report "<un-v1@test.org>")))
            "setup: v1 retired again")
        (process! (mk-email {:mid "<un-undo-2@test.org>"
                             :subject "Re: [PATCH] widget: improved fix"
                             :from "admin@test.org"
                             :date #inst "2026-07-05T10:00:00"
                             :in-reply-to "<un-v2@test.org>"
                             :refs ["<un-bug@test.org>" "<un-v1@test.org>" "<un-v2@test.org>"]
                             :body "Not closed.\n"}))
        (testing "a bug closed since by another email stays closed"
          (is (nil? (:report/closed (report "<un-v2@test.org>"))))
          (is (nil? (:report/closed (report "<un-v1@test.org>"))))
          (is (= "<un-by-hand@test.org>" (closer "<un-bug@test.org>"))))
        (finally
          (teardown! ctx))))))

(deftest applied-revision-respects-patch-triggers-opt-out
  (testing "Sources with :patch-triggers? false skip the upthread
            supersession, like every other :resolved propagation."
    (let [{:keys [conn] :as ctx} (setup-db!)]
      (try
        (store-and-process! conn
                            (mk-email {:mid "<nt-v1@test.org>"
                                       :subject "[PATCH] gadget: fix"
                                       :from "user@test.org"
                                       :date #inst "2026-07-01T10:00:00"
                                       :body "Initial patch.\n"})
                            "no-triggers")
        (store-and-process! conn
                            (assoc (mk-email {:mid "<nt-v2@test.org>"
                                              :subject "Re: [PATCH] gadget: better fix"
                                              :from "maint@test.org"
                                              :date #inst "2026-07-02T10:00:00"
                                              :in-reply-to "<nt-v1@test.org>"
                                              :body "Better version attached.\n"})
                                   :email/attachments
                                   [{:attachment/filename "0001-better.patch"}])
                            "no-triggers")
        (store-and-process! conn
                            (mk-email {:mid "<nt-applied@test.org>"
                                       :subject "Re: [PATCH] gadget: better fix"
                                       :from "admin@test.org"
                                       :date #inst "2026-07-03T09:00:00"
                                       :in-reply-to "<nt-v2@test.org>"
                                       :refs ["<nt-v1@test.org>" "<nt-v2@test.org>"]
                                       :body "Applied.\n"})
                            "no-triggers")
        (let [db (d/db conn)]
          (is (some? (:report/closed (get-report db "<nt-v2@test.org>"))))
          (is (nil? (:report/closed (get-report db "<nt-v1@test.org>")))
              "opt-out source: v1 stays open"))
        (finally
          (teardown! ctx))))))

;; ---------------------------------------------------------------------------
;; thread-lookup arbitration (pure)
;; ---------------------------------------------------------------------------

(deftest thread-step-arbitration
  (let [s0 {:all #{} :nearest nil :cand nil}]
    (testing "a root at the closest mid decides alone (patch shadows cover)"
      (is (= {:all #{1 2} :nearest #{1} :cand nil}
             (digest/thread-step s0 {:root 1 :encl #{2}}))))
    (testing "an enclosing-only hit stays undecided"
      (is (= {:all #{2 3} :nearest nil :cand #{2 3}}
             (digest/thread-step s0 {:root nil :encl #{2 3}}))))
    (testing "a later root inside the candidates is the closest container"
      (is (= #{2} (:nearest (digest/thread-step
                             {:all #{2 3} :nearest nil :cand #{2 3}}
                             {:root 2 :encl #{}})))))
    (testing "a later root outside the candidates settles on them"
      (is (= #{2 3} (:nearest (digest/thread-step
                               {:all #{2 3} :nearest nil :cand #{2 3}}
                               {:root 9 :encl #{}})))))
    (testing "a decided :nearest never moves, :all keeps growing"
      (is (= {:all #{1 7 9} :nearest #{1} :cand nil}
             (digest/thread-step {:all #{1} :nearest #{1} :cand nil}
                                 {:root 9 :encl #{7}}))))
    (testing "a mid with no report changes nothing"
      (is (= s0 (digest/thread-step s0 {:root nil :encl #{}}))))
    (testing "finalize settles an undecided walk on the candidates"
      (is (= {:all #{2 3} :nearest #{2 3}}
             (digest/finalize-thread-lookup
              {:all #{2 3} :nearest nil :cand #{2 3}}))))
    (testing "finalize with nothing found leaves :nearest nil"
      (is (= {:all #{} :nearest nil}
             (digest/finalize-thread-lookup s0))))))

;; ---------------------------------------------------------------------------
;; Failure recording: no duplicate, no noise
;; ---------------------------------------------------------------------------

(deftest pending-replay-records-denial-once
  (testing "A denied creation on a pending email is recorded once, not at each replay."
    (let [{:keys [conn] :as ctx} (setup-db!)
          recorded (atom [])]
      (try
        (with-redefs [commands/record-failure! (fn [entry] (swap! recorded conj entry))]
          ;; [ANN] is maintainer-only: denied on arrival, and the missing
          ;; In-Reply-To target leaves the email pending.
          (store-and-process! conn
                              (mk-email {:mid "<denied-ann@test.org>"
                                         :subject "[ANN] not allowed"
                                         :from "user@test.org"
                                         :date #inst "2026-04-01T11:00:00"
                                         :in-reply-to "<never-arrives@test.org>"
                                         :body "hello\n"})
                              "direct")
          (is (true? (pending? (d/db conn) "<denied-ann@test.org>")))
          (is (= 1 (count @recorded)) "denial recorded on arrival")
          (digest/flush-stale-pending! conn source-map sources 1)
          (is (false? (pending? (d/db conn) "<denied-ann@test.org>")))
          (is (= 1 (count @recorded)) "the TTL flush does not record it again"))
        (finally
          (teardown! ctx))))))

(deftest closed-report-bareword-records-no-scope-failure
  (testing "A bareword that cannot apply to a closed report is not scope-checked."
    (let [{:keys [conn] :as ctx} (setup-db!)
          recorded (atom [])
          smap     (assoc-in source-map ["direct" :commands]
                             {:closed {:scope :maintainer}})
          process! (fn [m]
                     (d/transact! conn [(assoc m :email/source "direct")])
                     (let [eid (lookup/email-eid (d/db conn) (:email/message-id m))]
                       (digest/process-email!
                        conn smap sources
                        (d/pull (d/db conn) digest/email-pull-pattern eid))))]
      (try
        (with-redefs [commands/record-failure! (fn [entry] (swap! recorded conj entry))]
          (process! (mk-email {:mid "<cl-bug@test.org>"
                               :subject "[BUG] crash"
                               :from "user@test.org"
                               :date #inst "2026-05-01T10:00:00"
                               :body "broken\n"}))
          (process! (mk-email {:mid "<cl-close@test.org>"
                               :subject "Re: [BUG] crash"
                               :from "admin@test.org"
                               :date #inst "2026-05-01T11:00:00"
                               :in-reply-to "<cl-bug@test.org>"
                               :body "Closed.\n"}))
          (is (some? (:report/closed (get-report (d/db conn) "<cl-bug@test.org>"))))
          (is (empty? @recorded))
          (process! (mk-email {:mid "<cl-late@test.org>"
                               :subject "Re: [BUG] crash"
                               :from "user@test.org"
                               :date #inst "2026-05-01T12:00:00"
                               :in-reply-to "<cl-bug@test.org>"
                               :body "Closed.\n"}))
          (is (empty? @recorded)
              "no :insufficient-scope failure for a no-op word on a closed report"))
        (finally
          (teardown! ctx))))))

(deftest failures-live-in-the-database
  (testing "A refused command is one :failure entity, idempotent on a re-digest."
    (let [{:keys [conn] :as ctx} (setup-db!)
          smap     (assoc-in source-map ["direct" :commands]
                             {:closed {:scope :maintainer}})
          process! (fn [m]
                     (d/transact! conn [(assoc m :email/source "direct")])
                     (let [eid (lookup/email-eid (d/db conn) (:email/message-id m))]
                       (digest/process-email!
                        conn smap sources
                        (d/pull (d/db conn) digest/email-pull-pattern eid))))
          failures (fn []
                     (map first (d/q '[:find (pull ?f [* {:failure/report [:report/message-id]}])
                                       :where [?f :failure/recorded-at]]
                                     (d/db conn))))]
      (try
        (process! (mk-email {:mid "<db-bug@test.org>"
                             :subject "[BUG] crash"
                             :from "user@test.org"
                             :date #inst "2026-05-01T10:00:00"
                             :body "broken\n"}))
        (process! (mk-email {:mid "<db-close@test.org>"
                             :subject "Re: [BUG] crash"
                             :from "user@test.org"
                             :date #inst "2026-05-01T11:00:00"
                             :in-reply-to "<db-bug@test.org>"
                             :body "Closed.\n"}))
        (let [[f :as all] (failures)]
          (is (= 1 (count all)))
          (is (= :insufficient-scope (:failure/reason f)))
          (is (= :maintainers (:failure/audience f)))
          (is (= "direct" (:failure/source f)))
          (is (= "user@test.org" (:failure/from f)))
          (is (= "Closed." (:failure/command f)))
          (is (= #inst "2026-05-01T11:00:00" (:failure/date f)))
          (is (inst? (:failure/recorded-at f)))
          (is (= "<db-bug@test.org>" (:report/message-id (:failure/report f))))
          ;; The same refusal recorded again is a no-op.
          (commands/record-failure! {:conn conn :source "direct"
                                     :from-addr "User@test.org"
                                     :email-date #inst "2026-05-01T11:00:00"
                                     :email-eid (lookup/email-eid (d/db conn) "<db-close@test.org>")
                                     :reason :insufficient-scope
                                     :command "Closed." :audience :maintainers})
          (is (= 1 (count (failures)))))
        (testing ":meta/created-at is stamped once"
          (tracking/ensure-created-at! conn)
          (let [born (fn [] (:meta/created-at
                             (d/pull (d/db conn) [:meta/created-at] [:meta/ident "global"])))
                t0   (born)]
            (is (inst? t0))
            (tracking/ensure-created-at! conn)
            (is (= t0 (born)))))
        (finally
          (teardown! ctx))))))

(deftest digested-email-stamps-last-modified
  (testing "bb export reads :meta/last-modified to skip a run: every digested email moves it."
    (let [{:keys [conn] :as ctx} (setup-db!)
          stamp (fn []
                  (let [db (d/db conn)]
                    (when-let [e (d/entid db [:meta/ident "global"])]
                      (:meta/last-modified (d/pull db [:meta/last-modified] e)))))]
      (try
        (is (nil? (stamp)))
        (store-and-process! conn
                            (mk-email {:mid "<stamp-1@test.org>"
                                       :subject "Hello"
                                       :from "user@test.org"
                                       :date #inst "2026-05-01T10:00:00"
                                       :body "No report, no command.\n"})
                            "direct")
        (is (inst? (stamp)))
        (finally
          (teardown! ctx))))))

(deftest topics-line-edits-subject-topics
  (testing "Topics: edits the list set by the subject, No topics: clears it"
    (let [{:keys [conn] :as ctx} (setup-db!)]
      (try
        (store-and-process! conn
                            (mk-email {:mid "<tp-bug@test.org>"
                                       :subject "[BUG parser input] Crash on empty input"
                                       :from "user@test.org"
                                       :date #inst "2026-03-01T10:00:00"
                                       :body "It crashes.\n"})
                            "direct")
        (store-and-process! conn
                            (mk-email {:mid "<tp-edit@test.org>"
                                       :subject "Re: [BUG parser input] Crash on empty input"
                                       :from "maint@test.org"
                                       :date #inst "2026-03-01T11:00:00"
                                       :in-reply-to "<tp-bug@test.org>"
                                       :body "Topics: -parser lexer.\n"})
                            "direct")
        (is (= "input lexer"
               (:report/topic-value (get-report (d/db conn) "<tp-bug@test.org>")))
            "-parser drops the subject topic, lexer is appended")
        (store-and-process! conn
                            (mk-email {:mid "<tp-clear@test.org>"
                                       :subject "Re: [BUG parser input] Crash on empty input"
                                       :from "maint@test.org"
                                       :date #inst "2026-03-01T12:00:00"
                                       :in-reply-to "<tp-edit@test.org>"
                                       :body "No topics.\n"})
                            "direct")
        (is (nil? (:report/topic-value (get-report (d/db conn) "<tp-bug@test.org>")))
            "No topics. clears the list")
        (finally
          (teardown! ctx))))))

;; ---------------------------------------------------------------------------
;; Regression tests: pending flag kept on failure, untagged v1 guard,
;; release scoped to its source
;; ---------------------------------------------------------------------------

(deftest pending-flag-kept-when-commands-throw
  (testing "A pending email whose Phase 3 throws stays pending for the
            TTL flush, without failing the email that rescues it nor
            the flush itself."
    (let [{:keys [conn] :as ctx} (setup-db!)
          orig   @#'digest/dispatch-commands!
          poison (fn [conn email & more]
                   (if (= "<pk-reply@test.org>" (:email/message-id email))
                     (throw (ex-info "boom" {}))
                     (apply orig conn email more)))]
      (try
        (store-and-process! conn
                            (mk-email {:mid "<pk-reply@test.org>"
                                       :subject "Re: [BUG] crash"
                                       :from "admin@test.org"
                                       :date #inst "2026-05-01T11:00:00"
                                       :in-reply-to "<pk-bug@test.org>"
                                       :body "Closed.\n"})
                            "direct")
        (is (true? (pending? (d/db conn) "<pk-reply@test.org>"))
            "Setup: the reply is pending while its parent is absent")
        (with-redefs [digest/dispatch-commands! poison]
          ;; The parent arrives; the rescued reply blows up in Phase 3.
          (store-and-process! conn
                              (mk-email {:mid "<pk-bug@test.org>"
                                         :subject "[BUG] crash"
                                         :from "user@test.org"
                                         :date #inst "2026-05-01T10:00:00"
                                         :body "broken\n"})
                              "direct")
          ;; A flush while it still fails does not throw either.
          (digest/flush-stale-pending! conn source-map sources 1))
        (let [db (d/db conn)]
          (is (some? (get-report db "<pk-bug@test.org>"))
              "the parent is processed despite its failing reply")
          (is (true? (pending? db "<pk-reply@test.org>"))
              "the failed reply must stay pending")
          (is (nil? (:report/closed (get-report db "<pk-bug@test.org>")))
              "its command was not applied"))
        ;; Once the failure is gone, the TTL flush applies the command.
        (digest/flush-stale-pending! conn source-map sources 1)
        (let [db (d/db conn)]
          (is (false? (pending? db "<pk-reply@test.org>"))
              "the flush clears the flag once processing succeeds")
          (is (some? (:report/closed (get-report db "<pk-bug@test.org>")))
              "the deferred command is applied by the flush"))
        (finally
          (teardown! ctx))))))

(deftest stale-untagged-v1-does-not-close-newer
  (testing "A late copy of an untagged [PATCH] spares the live v3,
            sent after it."
    (let [{:keys [conn] :as ctx} (setup-db!)]
      (try
        (store-and-process! conn
                            (mk-email {:mid "<uv-v1@test.org>"
                                       :subject "[PATCH] gadget: fix the frobnicator"
                                       :from "user@test.org"
                                       :date #inst "2026-06-01T10:00:00"
                                       :body "Initial patch.\n"})
                            "direct")
        (store-and-process! conn
                            (assoc (mk-email {:mid "<uv-v3@test.org>"
                                              :subject "Re: [PATCH v3] gadget: fix the frobnicator"
                                              :from "user@test.org"
                                              :date #inst "2026-06-03T10:00:00"
                                              :in-reply-to "<uv-v1@test.org>"
                                              :body "Third version.\n"})
                                   :email/attachments [{:attachment/filename "0003-fix.patch"}])
                            "direct")
        (store-and-process! conn
                            (assoc (mk-email {:mid "<uv-v1-copy@test.org>"
                                              :subject "Re: [PATCH] gadget: fix the frobnicator"
                                              :from "user@test.org"
                                              :date #inst "2026-06-01T11:00:00"
                                              :in-reply-to "<uv-v1@test.org>"
                                              :body "Initial patch (copy).\n"})
                                   :email/attachments [{:attachment/filename "0001-fix.patch"}])
                            "direct")
        (let [db (d/db conn)]
          (is (some? (get-report db "<uv-v1-copy@test.org>"))
              "the late v1 copy still creates its own report")
          (is (nil? (:report/closed (get-report db "<uv-v3@test.org>")))
              "the live v3 must NOT be closed by the untagged v1 copy"))
        (finally
          (teardown! ctx))))))

(deftest release-closes-only-its-own-source-changes
  (testing "[REL x] closes the open [CHG x] of its own source only."
    (let [{:keys [conn] :as ctx} (setup-db!)]
      (try
        (store-and-process! conn
                            (mk-email {:mid "<rs-chg-direct@test.org>"
                                       :subject "[CHG 7.7] Drop the old exporter"
                                       :from "admin@test.org"
                                       :date #inst "2026-06-01T10:00:00"
                                       :body "Change.\n"})
                            "direct")
        (store-and-process! conn
                            (mk-email {:mid "<rs-chg-other@test.org>"
                                       :subject "[CHG 7.7] Rename the frobnicator"
                                       :from "admin@test.org"
                                       :date #inst "2026-06-01T11:00:00"
                                       :body "Change.\n"})
                            "no-triggers")
        (store-and-process! conn
                            (mk-email {:mid "<rs-rel@test.org>"
                                       :subject "[REL 7.7] Version 7.7 released"
                                       :from "admin@test.org"
                                       :date #inst "2026-06-02T10:00:00"
                                       :body "Released.\n"})
                            "direct")
        (let [db (d/db conn)]
          (is (= :change (:report/type (get-report db "<rs-chg-other@test.org>")))
              "Setup: the other source's change exists")
          (is (some? (:report/closed (get-report db "<rs-chg-direct@test.org>")))
              "the release closes the change of its own source")
          (is (nil? (:report/closed (get-report db "<rs-chg-other@test.org>")))
              "the release must NOT close another source's change"))
        (finally
          (teardown! ctx))))))

(deftest untagged-resend-closes-earlier-revision
  (testing "An untagged [PATCH RESEND] sent after v2 replaces it: only a
            candidate sent after the untagged patch is spared."
    (let [{:keys [conn] :as ctx} (setup-db!)]
      (try
        (store-and-process! conn
                            (mk-email {:mid "<rs-v1@test.org>"
                                       :subject "[PATCH] gizmo: fix the frobnicator"
                                       :from "user@test.org"
                                       :date #inst "2026-06-01T10:00:00"
                                       :body "Initial patch.\n"})
                            "direct")
        (store-and-process! conn
                            (assoc (mk-email {:mid "<rs-v2@test.org>"
                                              :subject "Re: [PATCH v2] gizmo: fix the frobnicator"
                                              :from "user@test.org"
                                              :date #inst "2026-06-02T10:00:00"
                                              :in-reply-to "<rs-v1@test.org>"
                                              :body "Second version.\n"})
                                   :email/attachments [{:attachment/filename "0002-fix.patch"}])
                            "direct")
        (store-and-process! conn
                            (assoc (mk-email {:mid "<rs-resend@test.org>"
                                              :subject "Re: [PATCH RESEND] gizmo: fix the frobnicator"
                                              :from "user@test.org"
                                              :date #inst "2026-06-05T10:00:00"
                                              :in-reply-to "<rs-v1@test.org>"
                                              :body "Resend.\n"})
                                   :email/attachments [{:attachment/filename "0002-fix.patch"}])
                            "direct")
        (let [db (d/db conn)]
          (is (nil? (:report/closed (get-report db "<rs-resend@test.org>")))
              "the resend stays open")
          (is (= :superseded (:report/close-reason (get-report db "<rs-v2@test.org>")))
              "the earlier v2 is superseded by the later untagged resend"))
        (finally
          (teardown! ctx))))))

(deftest undigested-ancestor-does-not-anchor
  (testing "A parent stored but not digested (its digest failed and
            will be retried) leaves the reply pending: its digest then
            rescues the reply and applies the command."
    (let [{:keys [conn] :as ctx} (setup-db!)
          orig  @#'digest/thread-anchorable?
          calls (atom 0)
          bug   (assoc (mk-email {:mid "<ua-bug@test.org>"
                                  :subject "[BUG] crash"
                                  :from "user@test.org"
                                  :date #inst "2026-05-01T10:00:00"
                                  :body "broken\n"})
                       :email/source "direct")]
      (try
        ;; The parent is stored, undigested, before the anchor check.
        (with-redefs [digest/thread-anchorable?
                      (fn [db email]
                        (when (= 1 (swap! calls inc))
                          (d/transact! conn [bug]))
                        (orig db email))]
          (store-and-process! conn
                              (mk-email {:mid "<ua-reply@test.org>"
                                         :subject "Re: [BUG] crash"
                                         :from "admin@test.org"
                                         :date #inst "2026-05-01T11:00:00"
                                         :in-reply-to "<ua-bug@test.org>"
                                         :body "Closed.\n"})
                              "direct"))
        (is (true? (pending? (d/db conn) "<ua-reply@test.org>"))
            "the reply waits for its parent's digest")
        ;; The parent is digested at last.
        (let [db (d/db conn)]
          (digest/process-email! conn source-map sources
                                 (d/pull db digest/email-pull-pattern
                                         (lookup/email-eid db "<ua-bug@test.org>"))))
        (let [db (d/db conn)]
          (is (false? (pending? db "<ua-reply@test.org>"))
              "the parent's digest rescues the reply")
          (is (some? (:report/closed (get-report db "<ua-bug@test.org>")))
              "the reply's command is applied"))
        (finally
          (teardown! ctx))))))

;; ---------------------------------------------------------------------------
;; can-create-report? -- :restricted-types
;; ---------------------------------------------------------------------------

(defn- can-create? [source-cfg from-addr rtype]
  (digest/can-create-report? source-cfg from-addr {:type rtype}))

(deftest can-create-report-defaults
  (testing "Default restricted set covers announcement/release/change"
    (is (false? (can-create? {} "user@x.org" :announcement)))
    (is (false? (can-create? {} "user@x.org" :release)))
    (is (false? (can-create? {} "user@x.org" :change))))
  (testing "Other types pass by default"
    (is (true? (can-create? {} "user@x.org" :bug)))
    (is (true? (can-create? {} "user@x.org" :patch)))
    (is (true? (can-create? {} "user@x.org" :request)))))

(deftest can-create-report-empty-set-opens-everything
  (testing ":restricted-types #{} lets any sender create any type"
    (let [cfg {:restricted-types #{}}]
      (doseq [rtype [:bug :patch :request :announcement :release :change]]
        (is (true? (can-create? cfg "user@x.org" rtype))
            (str rtype " is open with empty :restricted-types"))))))

(deftest can-create-report-custom-set
  (testing "Custom restricted set restricts and opens types as declared"
    (let [cfg {:restricted-types #{:bug}}]
      (is (false? (can-create? cfg "user@x.org" :bug))
          ":bug is now restricted")
      (is (true? (can-create? cfg "user@x.org" :announcement))
          ":announcement is now open"))))

(deftest can-create-report-maintainer-always-passes
  (testing "A maintainer can create any restricted type"
    (is (true? (can-create? {:maintainers ["lead@x.org"]} "Lead@x.org" :announcement)))
    (is (true? (can-create? {:maintainers ["lead@x.org"] :restricted-types #{:bug}}
                            "lead@x.org" :bug)))))
