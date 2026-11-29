(ns bone.commands-test
  "Unit tests for the loose/strict :command-syntax modes.

  The matrix being verified: every Bone command (bareword, negative
  bareword, -by line, Date/Topic/Expiry/Deadline line, Superseded-by,
  role command) must be:

    - accepted with and without `!` prefix in :loose mode
    - accepted only with `!` prefix in :strict mode"
  (:require [clojure.test :refer [deftest is testing]]
            [bone.commands :as commands]
            [bone.common :as common]
            [bone.roles :as roles]))

(defn- src-cmds [strict?]
  (commands/build-source-commands
   {:command-syntax (if strict? :strict :loose)}))

;; ---------------------------------------------------------------------------
;; Barewords (simple + negative)
;; ---------------------------------------------------------------------------

(deftest word-loose-accepts-both-forms
  (let [sc (src-cmds false)]
    (testing "bare form"
      (is (some? (commands/detect-words :bug "Closed.\n" sc))))
    (testing "!-prefixed form"
      (is (some? (commands/detect-words :bug "!Closed.\n" sc))))))

(deftest word-strict-rejects-bare-form
  (let [sc (src-cmds true)]
    (testing "bare form rejected"
      (is (nil? (commands/detect-words :bug "Closed.\n" sc))))
    (testing "!-prefixed form accepted"
      (is (some? (commands/detect-words :bug "!Closed.\n" sc))))))

;; ---------------------------------------------------------------------------
;; Colon-line commands (-by, Deadline, Topic, Superseded-by) and negatives
;; ---------------------------------------------------------------------------

(defn- detect-with [strict? body]
  (let [sc (src-cmds strict?)]
    (commands/detect-lines :bug body nil nil (:line-patterns sc))))

(deftest line-values-exclude-trailing-punctuation
  (testing "a final period is sentence punctuation, not part of the address"
    (is (= "bob@x.org"
           (:email-address (first (detect-with false "Acked-by: bob@x.org.\n"))))))
  (testing "a final period is not part of a bare message-id"
    (is (= "<a@b.c>"
           (:target-message-id (first (detect-with false "Superseded-by: a@b.c.\n"))))))
  (testing "a bracketed message-id keeps working with a final period"
    (is (= "<a@b.c>"
           (:target-message-id (first (detect-with false "Superseded-by: <a@b.c>.\n"))))))
  (testing "a line naming several message-ids does not match"
    (is (empty? (detect-with false "Related-to: <a@b> <c@d>\n")))
    (is (empty? (detect-with false "Related-to: <a@b>, <c@d>\n"))))
  (testing "a line naming several addresses does not match"
    (is (empty? (detect-with false "Acked-by: A <a@x.org>, B <b@y.org>\n"))))
  (testing "parentheses and quotes around a bare address are not part of it"
    (is (= "bob@x.org"
           (:email-address (first (detect-with false "Acked-by: (bob@x.org)\n")))))
    (is (= "bob@x.org"
           (:email-address (first (detect-with false "Acked-by: bob@x.org)\n")))))
    (is (= "bob@x.org"
           (:email-address (first (detect-with false "Acked-by: \"bob@x.org\"\n")))))
    (is (= "bob@x.org"
           (:email-address (first (detect-with false "Acked-by: \"bob@x.org\" <bob@x.org>\n")))))
    (is (= "o'brien@x.org"
           (:email-address (first (detect-with false "Acked-by: o'brien@x.org\n")))))))

(deftest line-loose-accepts-bang-prefix
  ;; The bare forms are detect-lines-test's, in strict equality.
  (testing "-by line"
    (is (seq (detect-with false "!Acked-by: a@b.com\n"))))
  (testing "Deadline"
    (is (seq (detect-with false "!Deadline: 2026-06-15\n"))))
  (testing "Negative unset (Not X)"
    (is (seq (detect-with false "!Not acked\n"))))
  (testing "No X form"
    (is (seq (detect-with false "!No deadline\n"))))
  (testing "Superseded-by"
    (is (seq (detect-with false "!Superseded-by: <msg@example.com>\n"))))
  (testing "Supersedes"
    (is (seq (detect-with false "!Supersedes: <msg@example.com>\n"))))
  (testing "Not supersedes"
    (is (seq (detect-with false "!Not supersedes: <msg@example.com>\n")))))

(deftest line-strict-rejects-bare-form
  (testing "-by line"
    (is (empty? (detect-with true "Acked-by: a@b.com\n")))
    (is (seq    (detect-with true "!Acked-by: a@b.com\n"))))
  (testing "Deadline"
    (is (empty? (detect-with true "Deadline: 2026-06-15\n")))
    (is (seq    (detect-with true "!Deadline: 2026-06-15\n"))))
  (testing "Not acked"
    (is (empty? (detect-with true "Not acked\n")))
    (is (seq    (detect-with true "!Not acked\n"))))
  (testing "Superseded-by"
    (is (empty? (detect-with true "Superseded-by: <msg@example.com>\n")))
    (is (seq    (detect-with true "!Superseded-by: <msg@example.com>\n"))))
  (testing "Supersedes"
    (is (empty? (detect-with true "Supersedes: <msg@example.com>\n")))
    (is (seq    (detect-with true "!Supersedes: <msg@example.com>\n"))))
  (testing "Not supersedes"
    (is (empty? (detect-with true "Not supersedes: <msg@example.com>\n")))
    (is (seq    (detect-with true "!Not supersedes: <msg@example.com>\n")))))

;; ---------------------------------------------------------------------------
;; Role directives (Add/Remove maintainer) via pure parse-role-controls
;; ---------------------------------------------------------------------------

(deftest role-loose-accepts-both-forms
  (is (= 1 (count (roles/parse-role-controls "Add maintainer: a@b.com" false))))
  (is (= 1 (count (roles/parse-role-controls "!Add maintainer: a@b.com" false)))))

(deftest role-strict-rejects-bare-form
  (is (= 0 (count (roles/parse-role-controls "Add maintainer: a@b.com" true))))
  (is (= 1 (count (roles/parse-role-controls "!Add maintainer: a@b.com" true)))))

;; ---------------------------------------------------------------------------
;; build-source-commands shape
;; ---------------------------------------------------------------------------

(deftest build-source-commands-shape
  (testing "scalar :strict produces strict-syntax? true"
    (let [sc (commands/build-source-commands {:command-syntax :strict})]
      (is (true? (:strict-syntax? sc)))
      (is (some? (:word-patterns sc)))
      (is (some? (:line-patterns sc)))))
  (testing "scalar :loose produces strict-syntax? false"
    (let [sc (commands/build-source-commands {:command-syntax :loose})]
      (is (false? (:strict-syntax? sc)))))
  (testing "no :command-syntax defaults to loose"
    (let [sc (commands/build-source-commands {})]
      (is (false? (:strict-syntax? sc))))))

;; ---------------------------------------------------------------------------
;; Case-insensitive address caches
;; ---------------------------------------------------------------------------

(deftest word-tx-lowercases-address-cache
  (testing "build-word-tx stores :report/*-address lowercased regardless of
            the sender's from-address casing -- so downstream :setter-or-maintainer
            comparisons are stable even if the user's MUA rewrites address case"
    (let [word-result {:report/acked 999}
          [tx _ _] (commands/build-word-tx 42 word-result 999 "Alice@Example.COM" {})]
      (is (some (fn [datom] (= datom [:db/add 42 :report/acked-address "alice@example.com"]))
                tx)))))

;; ---------------------------------------------------------------------------
;; Reviewed-by (kernel-style synonym of Acked-by) and Reviewed bareword
;; ---------------------------------------------------------------------------

(deftest reviewed-by-sets-acked
  (testing "Reviewed-by: is a syntax synonym of Acked-by:"
    (is (= [{:action :set :attr :report/acked :email-address "x@y.com"
             :scope :user :id :acked-by}]
           (vec (detect-with false "Reviewed-by: x@y.com\n"))))
    (testing "kernel form with a display name"
      (is (= [{:action :set :attr :report/acked :email-address "x@y.com"
               :scope :user :id :acked-by}]
             (vec (detect-with false "Reviewed-by: Jane Doe <x@y.com>\n")))))
    (testing "Acked-by: keeps working"
      (is (= [{:action :set :attr :report/acked :email-address "x@y.com"
               :scope :user :id :acked-by}]
             (vec (detect-with false "Acked-by: x@y.com\n")))))
    (testing "strict mode still requires the ! prefix"
      (is (empty? (detect-with true "Reviewed-by: x@y.com\n")))
      (is (seq (detect-with true "!Reviewed-by: x@y.com\n"))))))

(deftest reviewed-bareword-is-not-a-default-acked-word
  ;; In loose mode a reply opener like "Reviewed v2 and found
  ;; problems." would ack with inverse polarity, so only the full
  ;; Reviewed-by: line is recognized by default; sources can add the
  ;; bareword via :words.
  (let [sc (src-cmds false)]
    (is (nil? (commands/detect-words :patch "Reviewed.\n" sc)))
    (is (nil? (commands/detect-words :patch "Reviewed v2 and found problems.\n" sc)))
    (testing "a source can opt in via :words"
      (let [sc (commands/build-source-commands
                {:command-syntax :loose
                 :commands {:acked {:words ["Acked" "Reviewed"]}}})]
        (is (some? (commands/detect-words :patch "Reviewed.\n" sc)))))))

(deftest not-word-negations-follow-the-vocabulary
  (testing "every default acked word has its Not form"
    (doseq [line ["Not acked.\n" "Not confirmed.\n" "Not approved.\n"]]
      (is (= [{:action :unset :attr :report/acked
               :scope :user :id :unacked}]
             (vec (detect-with false line)))
          line)))
  (testing "per-source synonyms gain their negation"
    (let [sc (commands/build-source-commands
              {:command-syntax :loose
               :commands {:owned {:words ["Owned" "Handled"]}}})]
      (is (= [{:action :unset :attr :report/owned
               :scope :user :id :unowned}]
             (vec (commands/detect-lines :bug "Not handled.\n" nil nil
                                         (:line-patterns sc)))))))
  (testing "strict mode still requires the ! prefix"
    (is (empty? (detect-with true "Not confirmed.\n")))
    (is (seq (detect-with true "!Not confirmed.\n"))))
  (testing "prose lines with trailing text do not match"
    (is (empty? (detect-with false "Not confirmed yet, will retest tomorrow.\n")))))

;; ---------------------------------------------------------------------------
;; Pure scope partitions and vote tx (decision layer of the ! functions)
;; ---------------------------------------------------------------------------

(deftest partition-words-by-scope-pure
  (let [wr {:report/closed true :report/acked true
            :report/close-reason :resolved}]
    (testing "default :user scope allows everything"
      (is (= {:allowed wr :denied []}
             (commands/partition-words-by-scope wr {} false))))
    (testing "a :maintainer override denies non-maintainers only"
      (let [{:keys [allowed denied]}
            (commands/partition-words-by-scope
             wr {:closed {:scope :maintainer}} false)]
        (is (= [:report/closed] denied))
        ;; close-reason is no bareword: it rides back onto the allowed
        ;; map and is only consumed when :report/closed is set.
        (is (= {:report/acked true :report/close-reason :resolved} allowed))))
    (testing "maintainers pass the same override"
      (is (= {:allowed wr :denied []}
             (commands/partition-words-by-scope
              wr {:closed {:scope :maintainer}} true))))
    (testing "everything denied yields a nil allowed map"
      (is (nil? (:allowed (commands/partition-words-by-scope
                           {:report/closed true}
                           {:closed {:scope :maintainer}} false)))))))

(deftest command-plan-pure
  (let [report {:report/email {:email/author-address "Reporter@x.org"}}
        email  (fn [from body] {:email/author-address from
                                :email/body-text body
                                :email/in-reply-to "<parent@x.org>"})
        body   "Acked.\nSupersedes: <old@x.org>\nAcked-by: carol@x.org\nUrgent.\n"
        plan   #(commands/command-plan report %1 (email "bob@x.org" body) {} false %2)]
    (testing "an open report: words, lines, no vote on a bug"
      (let [{:keys [closed? words denied lines vote]} (plan :bug nil)]
        (is (false? closed?))
        (is (= {:report/acked true :report/urgent true} words))
        (is (= [] denied))
        (is (= [:supersedes :acked-by] (mapv :id lines)))
        (is (nil? vote))))
    (testing "a closed report keeps its lines, nothing else"
      (let [{:keys [closed? words denied lines]}
            (commands/command-plan (assoc report :report/closed {:db/id 1})
                                   :bug (email "bob@x.org" body) {} false nil)]
        (is (true? closed?))
        (is (nil? words))
        (is (nil? denied))
        (is (= [:supersedes :acked-by] (mapv :id lines)))))
    (testing ":carrier-only keeps the carrier lines only"
      (let [{:keys [words lines vote]} (plan :request :carrier-only)]
        (is (nil? words))
        (is (= [:supersedes] (mapv :id lines)))
        (is (nil? vote))))
    (testing ":no-carrier drops them"
      (is (= [:acked-by] (mapv :id (:lines (plan :bug :no-carrier))))))
    (testing "a reporter cannot ack their own report, by word or by line"
      (let [{:keys [words lines]}
            (commands/command-plan report :bug
                                   (email "reporter@x.org"
                                          "Acked.\nAcked-by: Reporter@x.org\nUrgent.\n")
                                   {} false nil)]
        (is (= {:report/urgent true} words))
        (is (= [] lines))))
    (testing "a vote on an open request"
      (is (= :up (:vote (commands/command-plan report :request (email "bob@x.org" "+1\n")
                                               {} false nil)))))
    (testing "a scope denial is reported, not applied"
      (let [{:keys [words denied]}
            (commands/command-plan report :bug (email "bob@x.org" "Closed.\nAcked.\n")
                                   {:commands {:closed {:scope :maintainer}}} false nil)]
        (is (= {:report/acked true} (dissoc words :report/close-reason)))
        (is (= [:report/closed] denied))))))

(deftest describe-denied-word-labels
  (let [describe (var-get #'commands/describe-denied-word)]
    (is (= "Closed." (describe :report/closed)))
    (is (= "Acked." (describe :report/acked)))
    (is (= "Urgent." (describe :report/urgent)))))

(deftest partition-lines-by-scope-pure
  (let [lines [{:id :closed-by :action :set :attr :report/closed
                :scope :maintainer :email-address "a@b.c"}
               {:id :acked-by :action :set :attr :report/acked
                :scope :user :email-address "a@b.c"}]
        {:keys [allowed denied]}
        (commands/partition-lines-by-scope lines (delay {}) "x@y.z" false
                                           (constantly true))]
    (is (= [:acked-by] (mapv :id allowed)))
    (is (= [:closed-by] (mapv :id denied)))
    (testing "line-pred applies before the scope split"
      (is (= {:allowed [] :denied []}
             (commands/partition-lines-by-scope lines (delay {}) "x@y.z" false
                                                (constantly false)))))))

;; ---------------------------------------------------------------------------
;; Colon-line detection (loose mode, default vocabulary) and resolution
;; ---------------------------------------------------------------------------

(def ^:private loose-line-patterns
  (:line-patterns (src-cmds false)))

(defn- detect-lines
  "`commands/detect-lines` with the loose-mode default line patterns."
  ([report-type body-text] (detect-lines report-type body-text nil nil))
  ([report-type body-text overrides email-date]
   (commands/detect-lines report-type body-text overrides email-date
                          loose-line-patterns)))

(defn- iso [s] (common/parse-iso-date s))

(deftest detect-lines-test
  (testing "-by lines credit the named address, in every RFC 5322 form"
    (is (= [{:action :set :attr :report/acked :email-address "a@b.com" :scope :user :id :acked-by}]
           (detect-lines :bug "Acked-by: a@b.com\n")))
    (is (= [{:action :set :attr :report/owned :email-address "x@y.com" :scope :user :id :owned-by}]
           (detect-lines :bug "Owned-by: x@y.com\nIgnore this line\n")))
    (is (= [{:action :set :attr :report/owned :email-address "x@y.com" :scope :user :id :owned-by}]
           (detect-lines :bug "Thanks for the report.\nOwned-by: x@y.com\nWill look into it.\n")))
    (is (= [{:action :set :attr :report/owned :email-address "x@y.com" :scope :user :id :owned-by}]
           (detect-lines :bug "Owned-by: Some User <x@y.com>\n")))
    (is (= [{:action :set :attr :report/owned :email-address "x@y.com" :scope :user :id :owned-by}]
           (detect-lines :bug "Owned-by: <x@y.com>\n")))
    (testing "the domain needs a dot, the address a single @"
      (is (= [] (detect-lines :bug "Owned-by: alice@localhost\n")))
      (is (= [] (detect-lines :bug "Owned-by: alice@@host.com\n")))))
  (testing "Not and No unset"
    (is (= [{:action :unset :attr :report/acked :scope :user :id :unacked}]
           (detect-lines :bug "Not acked\n")))
    (is (= [{:action :unset :attr :report/urgent :scope :user :id :unurgent}]
           (detect-lines :bug "Not urgent\n")))
    (is (= [{:action :unset :attr :report/important :scope :user :id :unimportant}]
           (detect-lines :bug "Not important\n")))
    (is (= [{:action :unset-deadline :scope :user :id :undeadline}]
           (detect-lines :bug "No deadline\n")))
    (is (= [{:action :unset-topics :scope :user :id :untopic}]
           (detect-lines :bug "No topics\n")))
    (is (= [{:action :unset-expiry :scope :user :id :unexpiry}]
           (detect-lines :bug "No expiry\n"))))
  (testing "Topics edits"
    (is (= [{:action :set-topics :topics [[:add "my-topic"]] :scope :user :id :topic}]
           (detect-lines :bug "Topics: my-topic\n")))
    (is (= [{:action :set-topics :topics [[:remove "parser"] [:add "lexer"]]
             :scope :user :id :topic}]
           (detect-lines :bug "Topics: -parser lexer.\n"))))
  (testing "Deadline and Expiry dates, ISO or relative to the email date"
    (is (= [{:action :set-deadline :date (iso "2026-06-15") :scope :user :id :deadline}]
           (detect-lines :bug "Deadline: 2026-06-15\n")))
    (is (= [{:action :set-expiry :date (iso "2026-09-01") :scope :user :id :expiry}]
           (detect-lines :bug "Expiry: 2026-09-01\n")))
    (is (= [] (detect-lines :bug "Expiry: deadline\n"))
        "no longer a command: :inactive-after :deadline lives in the config")
    (is (= [{:action :set-deadline :date (iso "2026-02-09") :scope :user :id :deadline}]
           (detect-lines :bug "Deadline: 30d\n" nil (iso "2026-01-10"))))
    (is (= [{:action :set-expiry :date (iso "2026-01-06") :scope :user :id :expiry}]
           (detect-lines :bug "Expiry: 3d\n" nil (iso "2026-01-03"))))
    (is (= (iso "2026-02-14")
           (:date (first (detect-lines :bug "Expiry: 1m 2w\n" nil (iso "2026-01-01")))))
        "compound duration")
    (is (= [{:action :set-expiry :date (iso "2026-09-01") :scope :user :id :expiry}]
           (detect-lines :announcement "Expiry: 2026-09-01\n"))
        "Expiry applies to every report type"))
  (testing "several lines, prose, nothing"
    (is (= [{:action :set :attr :report/acked :email-address "a@b.com" :scope :user :id :acked-by}
            {:action :set-deadline :date (iso "2026-07-01") :scope :user :id :deadline}
            {:action :set-topics :topics [[:add "urgent-fix"]] :scope :user :id :topic}]
           (detect-lines :bug "Acked-by: a@b.com\nDeadline: 2026-07-01\nTopics: urgent-fix\n")))
    (is (= [] (detect-lines :bug "Just a normal reply.\n")))
    (is (nil? (detect-lines :bug nil)))))

(deftest detect-lines-message-id-forms
  (let [superseded-by [{:action :set-superseded :attr :rel/supersedes
                        :target-message-id "<msg@example.com>" :scope :user :id :superseded-by}]]
    (testing "Superseded-by: angle brackets, URL prefix, public-inbox URL, bare id"
      (is (= superseded-by (detect-lines :bug "Superseded-by: <msg@example.com>\n")))
      (is (= superseded-by (detect-lines :bug "Superseded-by: https://orgmode.org/list/<msg@example.com>\n")))
      (is (= superseded-by (detect-lines :bug "Superseded-by: https://list.orgmode.org/orgmode/msg@example.com/\n")))
      (is (= superseded-by (detect-lines :bug "Superseded-by: https://list.orgmode.org/orgmode/msg@example.com\n")))
      (is (= superseded-by (detect-lines :bug "Superseded-by: msg@example.com\n"))))
    (testing "public-inbox thread view and fragment after the message-id"
      (doseq [tail ["/T/#t" "/T/" "/t/#u" "/T" "/#t" "/T/#t."]]
        (is (= superseded-by
               (detect-lines :bug (str "Superseded-by: https://list.orgmode.org/msg@example.com" tail "\n")))
            tail)))
    (testing "an archive URL without a message-id is no message-id"
      (is (= [] (detect-lines :bug "Superseded-by: https://lists.gnu.org/archive/html/emacs-orgmode/2026-11/msg00183.html\n")))
      (is (= [] (detect-lines :bug "Superseded-by: https://list.orgmode.org/msg@example.com/raw\n"))))
    (testing "a URL whose @ segment is not the last is no message-id"
      (is (= [] (detect-lines :bug "Superseded-by: https://example.com/foo@bar/baz.html\n"))))
    (testing "Supersedes and the two unsets"
      (is (= [{:action :set-supersedes :attr :rel/supersedes :target-message-id "<msg@example.com>" :scope :user :id :supersedes}]
             (detect-lines :bug "Supersedes: <msg@example.com>\n")))
      (is (= [{:action :unset-superseded :attr :rel/supersedes-from :scope :user :id :unsuperseded-by :target-message-id "<msg@example.com>"}]
             (detect-lines :bug "Not superseded-by: <msg@example.com>\n")))
      (is (= [{:action :unset-supersedes :attr :rel/supersedes-to :scope :user :id :unsupersedes :target-message-id "<msg@example.com>"}]
             (detect-lines :bug "Not supersedes: <msg@example.com>\n"))))))

(deftest resolve-commands-test
  (testing "the last of a set and its unset wins"
    (is (= {:set {} :unset #{:report/acked}}
           (commands/resolve-commands [{:action :set :attr :report/acked :email-address "a@b.com"}
                                       {:action :unset :attr :report/acked}])))
    (is (= {:set {:report/acked "a@b.com"} :unset #{}}
           (commands/resolve-commands [{:action :unset :attr :report/acked}
                                       {:action :set :attr :report/acked :email-address "a@b.com"}])))
    (is (= {:set {} :unset #{} :undeadline? true}
           (commands/resolve-commands [{:action :set-deadline :date (iso "2026-06-01")}
                                       {:action :unset-deadline}])))
    (is (= {:set {} :unset #{} :deadline (iso "2026-06-01")}
           (commands/resolve-commands [{:action :unset-deadline}
                                       {:action :set-deadline :date (iso "2026-06-01")}])))
    (is (= {:set {} :unset #{} :expiry (iso "2026-09-01")}
           (commands/resolve-commands [{:action :set-expiry :date (iso "2026-09-01")}])))
    (is (= {:set {} :unset #{} :unexpiry? true}
           (commands/resolve-commands [{:action :set-expiry :date (iso "2026-09-01")}
                                       {:action :unset-expiry}]))))
  (testing "topics edits accumulate; a clear drops the edits before it"
    (is (= {:set {} :unset #{} :topics [[:add "first"] [:remove "second"]]}
           (commands/resolve-commands [{:action :set-topics :topics [[:add "first"]]}
                                       {:action :set-topics :topics [[:remove "second"]]}])))
    (is (= {:set {} :unset #{} :untopic? true}
           (commands/resolve-commands [{:action :set-topics :topics [[:add "foo"]]}
                                       {:action :unset-topics}])))
    (is (= {:set {} :unset #{} :untopic? true :topics [[:add "bar"]]}
           (commands/resolve-commands [{:action :set-topics :topics [[:add "foo"]]}
                                       {:action :unset-topics}
                                       {:action :set-topics :topics [[:add "bar"]]}]))))
  (testing "supersession: the unset after a set wins, in both directions"
    (is (= {:set {} :unset #{} :superseded-by "<mid@host>"}
           (commands/resolve-commands [{:action :set-superseded :target-message-id "<mid@host>"}])))
    (is (= {:set {} :unset #{} :unsuperseded-by? true :unsuperseded-by-mid "<mid@host>"}
           (commands/resolve-commands [{:action :unset-superseded :target-message-id "<mid@host>"}])))
    (is (= {:set {} :unset #{} :unsuperseded-by? true :unsuperseded-by-mid "<mid@host>"}
           (commands/resolve-commands [{:action :set-superseded :target-message-id "<mid@host>"}
                                       {:action :unset-superseded :target-message-id "<mid@host>"}])))
    (is (= {:set {} :unset #{} :supersedes "<mid@host>"}
           (commands/resolve-commands [{:action :set-supersedes :target-message-id "<mid@host>"}])))
    (is (= {:set {} :unset #{} :unsupersedes? true :unsupersedes-mid "<mid@host>"}
           (commands/resolve-commands [{:action :set-supersedes :target-message-id "<mid@host>"}
                                       {:action :unset-supersedes :target-message-id "<mid@host>"}])))))

;; ---------------------------------------------------------------------------
;; Votes
;; ---------------------------------------------------------------------------

(deftest detect-vote-test
  (testing "up, down and null votes, with their mirror forms and trailing text"
    (is (= :up (commands/detect-vote "+1\n")))
    (is (= :up (commands/detect-vote "+1 thanks")))
    (is (= :up (commands/detect-vote "+1, great idea")))
    (is (= :up (commands/detect-vote "+1.")))
    (is (= :up (commands/detect-vote "1+")))
    (is (= :up (commands/detect-vote "1+ ")))
    (is (= :down (commands/detect-vote "-1")))
    (is (= :down (commands/detect-vote "1-")))
    (is (= :down (commands/detect-vote "-1 nope")))
    (is (= :down (commands/detect-vote "1-.")))
    (is (= :null (commands/detect-vote "+0")))
    (is (= :null (commands/detect-vote "-0")))
    (is (= :null (commands/detect-vote "0+")))
    (is (= :null (commands/detect-vote "0-")))
    (is (= :null (commands/detect-vote "+0, meh"))))
  (testing "numbers that are not votes"
    (is (nil? (commands/detect-vote "+10")))
    (is (nil? (commands/detect-vote "+1abc")))
    (is (nil? (commands/detect-vote "1+2")))
    (is (nil? (commands/detect-vote "-10")))
    (is (nil? (commands/detect-vote "-1a")))
    (is (nil? (commands/detect-vote "1-2")))
    (is (nil? (commands/detect-vote "+0x")))
    (is (nil? (commands/detect-vote "nothing here")))
    (is (nil? (commands/detect-vote "")))
    (is (nil? (commands/detect-vote nil)))))

(deftest detect-vote-ignores-code-and-patches
  (testing "numbers in code or markup are not votes"
    (is (nil? (commands/detect-vote "  (S-left lambda nil (org-ref-swap-citation-link -1))")))
    (is (nil? (commands/detect-vote "1-\\nu & \\nu & 0 \\\\")))
    (is (nil? (commands/detect-vote "see +1/-1 in the table"))))
  (testing "hunk headers of a pasted patch are not votes"
    (is (nil? (commands/detect-vote
               "Quick fix below.\n\ndiff --git a/x.el b/x.el\n--- a/x.el\n+++ b/x.el\n@@ -1 +1 @@\n-a\n+b")))
    (is (nil? (commands/detect-vote "@@ -1,7 +1,7 @@ (defun foo ()"))))
  (testing "a vote before the pasted patch still counts"
    (is (= :up (commands/detect-vote
                "+1, and here is a fixup:\n\ndiff --git a/x.el b/x.el\n@@ -1 +1 @@\n-a\n+b"))))
  (testing "votes followed by punctuation still count"
    (is (= :up (commands/detect-vote "+1!!")))
    (is (= :down (commands/detect-vote "-1: this breaks the agenda")))))

(deftest detect-vote-ignores-quoted-lines
  (testing "a vote appearing only in quoted text does not count"
    (is (nil? (commands/detect-vote "> +1")))
    (is (nil? (commands/detect-vote "Bob wrote:\n> +1\n\nAgreed, but no vote here."))))
  (testing "a quoted vote cannot invert the sender's actual vote"
    (is (= :down (commands/detect-vote "> +1\n-1 from me")))
    (is (= :down (commands/detect-vote "Bob wrote:\n> +1\n\n-1 from me."))))
  (testing "unquoted votes still detect"
    (is (= :up (commands/detect-vote "+1")))
    (is (= :up (commands/detect-vote "I agree\n+1\nthanks")))))

(deftest vote-tx-pure
  (testing "first vote creates the voter's entity"
    (is (= {:vote/key "k" :vote/report 1 :vote/email 2
            :vote/value :up :vote/voter "a@b.c"}
           (commands/vote-tx {:vote-key "k" :report-eid 1 :email-eid 2
                              :voter-addr "a@b.c" :existing nil
                              :current nil :vote :up}))))
  (testing "a revote targets the existing entity by :db/id"
    (is (= {:db/id 7 :vote/email 2 :vote/value :down}
           (commands/vote-tx {:vote-key "k" :report-eid 1 :email-eid 2
                              :voter-addr "a@b.c" :existing 7
                              :current :up :vote :down}))))
  (testing "an unchanged revote is a no-op"
    (is (nil? (commands/vote-tx {:existing 7 :current :up :vote :up})))))

;; ---------------------------------------------------------------------------
;; Topics: line -- signed space-separated tokens, no comma
;; ---------------------------------------------------------------------------

(defn- topics-line [body]
  (let [lines (detect-with false body)]
    (is (= 1 (count lines)) body)
    (:topics (first lines))))

(deftest topics-line-parsing
  (testing "bare words add, - removes, + adds explicitly"
    (is (= [[:add "easy"]] (topics-line "Topics: easy.\n")))
    (is (= [[:remove "parser"] [:add "lexer"]]
           (topics-line "Topics: -parser lexer\n")))
    (is (= [[:add "a"] [:remove "b"] [:add "c"]]
           (topics-line "Topics: +a -b c.\n"))))
  (testing "dotted and slashed subject topics are tokens"
    (is (= [[:remove "org-demo.html"] [:add "net/mlx5e"]]
           (topics-line "Topics: -org-demo.html net/mlx5e.\n"))))
  (testing "non-ASCII letters are word characters"
    (is (= [[:remove "éditeur"] [:add "lexer"]]
           (topics-line "Topics: -éditeur lexer.\n"))))
  (testing "a sign needs a word behind it"
    (is (empty? (detect-with false "Topics: -\n")))
    (is (empty? (detect-with false "Topics: --foo\n"))))
  (testing "a trailing dot is line punctuation, not part of the token"
    (is (= [[:add "lexer"]] (topics-line "Topics: lexer.\n"))))
  (testing "comma-separated and prose lines are not commands"
    (is (empty? (detect-with false "Topics: a, b.\n")))
    (is (empty? (detect-with false "Topics: async LaTeX preview, org-ql integration, and multi-page export.\n"))))
  (testing "strict mode requires the ! prefix"
    (is (empty? (detect-with true "Topics: easy.\n")))
    (is (= [[:add "easy"]]
           (:topics (first (detect-with true "!Topics: easy.\n")))))))

(deftest apply-topic-ops-folds-over-current
  (testing "adds append, removes drop, case-insensitively"
    (is (= "topic2 topic3"
           (commands/apply-topic-ops "topic1 topic2"
                                     [[:remove "topic1"] [:add "topic3"]])))
    (is (= "parser" (commands/apply-topic-ops "parser" [[:add "Parser"]])))
    (is (= "b" (commands/apply-topic-ops "A b" [[:remove "a"]]))))
  (testing "nil when nothing is left, from nil or from a full list"
    (is (nil? (commands/apply-topic-ops nil [[:remove "x"]])))
    (is (nil? (commands/apply-topic-ops "x" [[:remove "x"]])))
    (is (= "easy" (commands/apply-topic-ops nil [[:add "easy"]])))))

(deftest topics-tx-reads-current-value
  (let [tx (fn [current resolved]
             (commands/build-lines-tx 42 7 (merge {:set {} :unset #{}} resolved) current))]
    (testing "edits fold over the stored list"
      (is (= [[:db/add 42 :report/topic 7]
              [:db/add 42 :report/topic-value "topic2 topic3"]]
             (tx {:report/topic-value "topic1 topic2"}
                 {:topics [[:remove "topic1"] [:add "topic3"]]}))))
    (testing "an edit that changes nothing transacts nothing"
      (is (empty? (tx {:report/topic-value "parser"} {:topics [[:add "parser"]]}))))
    (testing "No topics retracts the pair"
      (is (= [[:db/retract 42 :report/topic 9]
              [:db/retract 42 :report/topic-value "parser"]]
             (tx {:report/topic {:db/id 9} :report/topic-value "parser"}
                 {:untopic? true}))))
    (testing "No topics then Topics: starts from an empty list"
      (is (= [[:db/add 42 :report/topic 7]
              [:db/add 42 :report/topic-value "easy"]]
             (tx {:report/topic {:db/id 9} :report/topic-value "parser"}
                 {:untopic? true :topics [[:add "easy"]]}))))))
