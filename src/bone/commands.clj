;; Copyright (c) 2026 Bastien Guerry <bzg@gnu.org>
;; SPDX-License-Identifier: EPL-2.0
;; License-Filename: LICENSES/EPL-2.0.txt

(ns bone.commands
  "Unified command detection, resolution, and application."
  (:require [clojure.string :as str]
            [datalevin.core :as d]
            [taoensso.timbre :as log]
            [bone.common :as common]
            [bone.lookup :as lookup]
            [bone.commands.registry :refer [commands-by-id line-commands
                                            attr->word-cmd word-id->attr
                                            proxy-state-attrs
                                            address-attrs setter-ref-attrs
                                            cross-ref-line-ids
                                            patch-closure-effects]]
            [bone.detect :as detect]
            [bone.periods :as periods]
            [bone.relations :as rel]
            [bone.tracking :as tracking])
  (:import [java.time LocalDate ZoneOffset]
           [java.util Date]))

;; ---------------------------------------------------------------------------
;; Trailing punctuation
;; ---------------------------------------------------------------------------

(def trailing-punct "[.,;:?!]")

;; ---------------------------------------------------------------------------
;; Topics: payload
;;
;; Space-separated words, each optionally signed: `-word` removes,
;; `+word` or `word` adds.  A word starts with a letter, digit or `_`
;; and continues with those or `-`, possibly joined by `.` or `/` (so
;; subject topics like org-demo.html or net/mlx5e can be removed); a
;; trailing `.` stays line punctuation.  No comma: a prose line such
;; as "Topics: async preview, org-ql, and export." must not parse as
;; a command.
;; ---------------------------------------------------------------------------

(def ^:private topics-word-re
  (let [w "[\\p{L}\\p{N}_][\\p{L}\\p{N}_-]*"]
    (str w "(?:[./]" w ")*")))

(def ^:private topic-ops-re
  (str "[+-]?" topics-word-re "(?:\\s+[+-]?" topics-word-re ")*"))

(defn parse-topic-ops
  "Split a matched Topics: payload into [[:add|:remove word] ...],
  left to right."
  [s]
  (mapv (fn [tok]
          (if (str/starts-with? tok "-")
            [:remove (subs tok 1)]
            [:add (str/replace tok #"^\+" "")]))
        (str/split s #"\s+")))

(defn format-topic-ops
  "Render ops back to the Topics: payload form: `-tok` for removes,
  bare for adds."
  [ops]
  (str/join " " (map (fn [[op t]] (str (when (= :remove op) "-") t)) ops)))

(defn apply-topic-ops
  "Fold `ops` into the space-separated topic string `current` (nil or
  blank = none).  Adds append unless already present, removes drop
  every match; both compare case-insensitively.  Returns the new
  string, nil when no topic is left."
  [current ops]
  (let [same? (fn [a b] (= (str/lower-case a) (str/lower-case b)))
        v     (reduce (fn [acc [op t]]
                        (case op
                          :add    (if (some #(same? % t) acc) acc (conj acc t))
                          :remove (into [] (remove #(same? % t)) acc)))
                      (if (str/blank? current) [] (str/split current #"\s+"))
                      ops)]
    (when (seq v) (str/join " " v))))

;; ---------------------------------------------------------------------------
;; Pattern compilation
;; ---------------------------------------------------------------------------

(def ^:private strict-punct-actions
  "Trigger actions that must NOT accept bare whitespace as a separator
  (too many false positives with ordinary prose, e.g. \"Important note:\")."
  #{:urgent :important})

(defn- word-pattern [strict-punct? strict-syntax? & words]
  (re-pattern
   (str "(?m)^" (common/bang-prefix strict-syntax?)
        "(" (str/join "|" (map #(java.util.regex.Pattern/quote %) words))
        ")(?:" trailing-punct (when-not strict-punct? "|\\s") "|$)")))

(defn- line-pattern [strict-syntax? {:keys [syntax param]} syntaxes]
  (let [qs       (if (seq syntaxes)
                   (str "(?:"
                        (str/join "|" (map #(java.util.regex.Pattern/quote %)
                                           syntaxes))
                        ")")
                   (java.util.regex.Pattern/quote syntax))
        prefix   (common/bang-prefix strict-syntax?)
        addr     common/address-re                     ; email address (dot required)
        mid      "[^<>\\s]+@[^<>\\s]+"                  ; bracketed message-id
        ;; A bare mid never ends with sentence punctuation either.
        mid-path "[^/<>\\s]+@[^/<>\\s]*[^/<>\\s.,;:?!]" ; mid in path or bare
        ;; What may follow a mid in an archive URL: public-inbox's
        ;; thread view (/T/, /t/) and a fragment (#t, #u, ...).
        url-tail "(?:/(?:[Tt]/?)?)?(?:#[^\\s]*?)?"]
    (re-pattern
     (case param
       ;; [^<]* (not .*) before a bracketed value: a line naming several
       ;; <...> values does not match, instead of keeping the last one.
       :email-address    (str "^" prefix qs ":\\s+(?:[^<]*<(" addr ")>|[(\"']?(" addr ")[)\"']?)" trailing-punct "?\\s*$")
       :date-or-duration (str "^" prefix qs ":\\s+(\\d{4}-\\d{2}-\\d{2}|\\d+[dwmy](?:\\s+\\d+[dwmy])*)" trailing-punct "?\\s*$")
       :topics           (str "^" prefix qs ":\\s+(" topic-ops-re ")" trailing-punct "?\\s*$")
       :message-id       (str "^" prefix qs ":\\s+(?:[^<]*<(" mid ")>|.*/(" mid-path ")" url-tail "|(" mid-path "))" trailing-punct "?\\s*$")
       (str "^" prefix qs trailing-punct "?\\s*$")))))

(def ^:private compile-word-patterns
  "Compile an action=>words map into action=>regex."
  (memoize
   (fn [strict-syntax? action-map]
     (into {}
           (map (fn [[k words]]
                  [k (apply word-pattern
                            (contains? strict-punct-actions k)
                            strict-syntax?
                            words)]))
           action-map))))

(defn- command-syntaxes
  "Alternative syntaxes of a line command, nil for the single default.
  Explicit :syntaxes win; unset commands carrying :not-words accept
  the \"Not <word>\" negation of every word in the state's resolved
  vocabulary."
  [cmd commands-map]
  (or (:syntaxes cmd)
      (when-let [words (some->> (:not-words cmd) (get commands-map) seq)]
        (mapv #(str "Not " (str/lower-case %)) words))))

(def ^:private compile-line-patterns
  "Compile colon-line command patterns for a syntax mode."
  (memoize
   (fn [strict-syntax? commands-map]
     (mapv (fn [cmd]
             [cmd (line-pattern strict-syntax? cmd
                                (command-syntaxes cmd commands-map))])
           line-commands))))

(defn build-source-commands
  "Return a source-commands descriptor with keys:
    :word-patterns  -- {cmd-id regex} compiled bareword patterns
    :line-patterns  -- [[cmd pattern] ...] compiled colon-line patterns
    :strict-syntax? -- boolean (true when :command-syntax is :strict)
    :overrides      -- per-command :scope/:report-types overrides"
  [source-cfg]
  (let [commands       (common/resolve-commands-map source-cfg)
        strict-syntax? (= :strict (common/resolve-command-syntax source-cfg))]
    {:word-patterns  (compile-word-patterns strict-syntax? commands)
     :line-patterns  (compile-line-patterns strict-syntax? commands)
     :strict-syntax? strict-syntax?
     :overrides      (common/resolve-command-overrides source-cfg)}))

;; ---------------------------------------------------------------------------
;; Detection (pure)
;; ---------------------------------------------------------------------------

(defn- detect-close-reason
  "Close reason from the first matched closing word, using the
  precompiled :closed pattern from :word-patterns."
  [closed-pattern body-text]
  (when-let [[_ matched] (re-find closed-pattern body-text)]
    (get common/close-reasons matched :resolved)))

(defn- parse-date-iso [s]
  (or (common/parse-iso-date s)
      (do (log/warn "Invalid ISO date in command:" s)
          nil)))

(defn- parse-date-or-duration
  "Parse a YYYY-MM-DD date string or a duration like '2d', '3w', '1m 2w'.
  Durations are resolved to an absolute date relative to `as-of` (a
  java.util.Date, typically the email's date-sent).  Falls back to today
  when `as-of` is nil."
  [s as-of]
  (if (re-matches #"\d{4}-\d{2}-\d{2}" s)
    (parse-date-iso s)
    (let [days (common/parse-delay s)
          base (if as-of
                 (LocalDate/ofInstant (.toInstant ^Date as-of) ZoneOffset/UTC)
                 (LocalDate/now ZoneOffset/UTC))]
      (-> base (.plusDays days) (.atStartOfDay ZoneOffset/UTC) .toInstant Date/from))))

(defn- match-words [patterns body-text]
  (into {}
        (keep (fn [[k p]]
                (when-let [attr (word-id->attr k)]
                  (when (re-find p body-text) [attr true]))))
        patterns))

(defn detect-words
  "Detect bareword command matches in `body-text` for a given
  `report-type`, using the precompiled vocabulary in `source-commands`."
  [report-type body-text {:keys [word-patterns overrides]}]
  (when body-text
    (let [all-sets (match-words word-patterns body-text)
          reason   (when (:report/closed all-sets)
                     (detect-close-reason (get word-patterns :closed) body-text))
          filtered (into {}
                        (keep (fn [[attr :as entry]]
                                (let [cmd (attr->word-cmd attr)
                                      rt  (or (:report-types (get overrides (:id cmd)))
                                              (:report-types cmd))]
                                  (when (or (nil? rt) (contains? rt report-type)) entry))))
                         all-sets)
          ;; Only attach close-reason when :report/closed survived filtering.
          result   (cond-> filtered
                     (and reason (:report/closed filtered))
                     (assoc :report/close-reason reason))]
      (when (seq result) result))))

(defn detect-lines
  "Detect colon-line commands in `body-text`, using the precompiled
  line patterns in `compiled` (from `build-source-commands`)."
  [report-type body-text overrides email-date compiled]
  (when body-text
    (->> (str/split-lines body-text)
         (keep (fn [line]
                 (some (fn [[{:keys [id action attr param scope report-types]} pattern]]
                         (let [rt (or (:report-types (get overrides id)) report-types)
                               sc (or (:scope (get overrides id)) scope)]
                           (when (or (nil? rt) (contains? rt report-type))
                             (when-let [m (re-matches pattern line)]
                               (let [capture (fn [] (some #(nth m % nil) (range 1 (count m))))
                                     base    (case param
                                               :email-address    {:action action :attr attr
                                                                  :email-address (capture)}
                                               :date-or-duration (when-let [d (parse-date-or-duration (capture) email-date)]
                                                                   {:action action :date d})
                                               :topics           {:action action :topics (parse-topic-ops (capture))}
                                               :message-id       {:action action :attr attr
                                                                  :target-message-id (str "<" (capture) ">")}
                                               (cond-> {:action action}
                                                 (= :unset action) (assoc :attr attr)))]
                                 (when base (assoc base :scope sc :id id)))))))
                       compiled)))
         vec)))

;; ---------------------------------------------------------------------------
;; Command failure recording
;; ---------------------------------------------------------------------------

(defn failure-entity
  "Pure: the :failure/* entity of a refused command.  `ctx` carries
  :source, :from-addr, :email-date, :reason, :command and :audience
  (:author by default), plus :email-eid and :report-eid when known.
  :failure/key makes the same refusal on a re-digest a no-op."
  [{:keys [source from-addr email-date email-eid report-eid reason command audience]}
   ^Date now]
  (let [from (str/lower-case from-addr)]
    (cond-> {:failure/key         (common/sha256
                                   (str/join "|" [source from (or email-eid email-date)
                                                  (name reason) command]))
             :failure/source      source
             :failure/from        from
             :failure/date        (or email-date now)
             ;; Wall-clock time: the notifier watermarks on this, not on
             ;; :failure/date -- a delayed email must still be notified.
             :failure/recorded-at now
             :failure/reason      reason
             :failure/command     command
             :failure/audience    (or audience :author)}
      email-eid  (assoc :failure/email email-eid)
      report-eid (assoc :failure/report report-eid))))

(defn record-failure!
  "Record a command failure in the database for later notification,
  once: the same refusal on a re-digest is a no-op.  :audience routes
  the entry: :author = the sending address (default, typo-class
  failures), :maintainers = every subscriber on the source.  `ctx` is
  `failure-entity`'s, plus :conn."
  [{:keys [conn reason command from-addr] :as ctx}]
  (let [entity (failure-entity ctx (Date.))]
    ;; entid on the unique key, never a d/q on it (AVE index).
    (when-not (d/entid (d/db conn) [:failure/key (:failure/key entity)])
      (d/transact! conn [entity])
      (log/info "Command failure:" reason command "from" from-addr
                (str "(audience: " (name (:failure/audience entity)) ")")))))

(defn resolve-commands
  "Fold a seq of parsed colon-line commands into a summary map.
  NOT for bareword results (which map attrs to `true`, not addresses)."
  [lines]
  (reduce (fn [acc {:keys [action attr email-address date topics target-message-id]}]
            (case action
              :set   (-> acc (assoc-in [:set attr] email-address) (update :unset disj attr))
              :unset (-> acc (update :set dissoc attr) (update :unset conj attr))
              :set-deadline   (-> acc (assoc :deadline date) (dissoc :undeadline?))
              :unset-deadline (-> acc (dissoc :deadline) (assoc :undeadline? true))
              :set-expiry     (-> acc (assoc :expiry date) (dissoc :unexpiry?))
              :unset-expiry   (-> acc (dissoc :expiry) (assoc :unexpiry? true))
              ;; Topic edits accumulate in order; a clear drops the
              ;; edits before it and leaves :untopic? as the base for
              ;; the ones after it.
              :set-topics     (update acc :topics (fnil into []) topics)
              :unset-topics   (-> acc (dissoc :topics) (assoc :untopic? true))
              ;; All relation actions carry a mid (the `:param :message-id`
              ;; in the registry guarantees the parser captured one).
              ;; Superseded-by: and Duplicate-of: both close this report,
              ;; so they are mutually exclusive: the last line wins (same
              ;; rule as repeated lines of one command).
              :set-superseded   (-> acc (assoc  :superseded-by target-message-id)
                                       (dissoc :unsuperseded-by? :unsuperseded-by-mid
                                               :duplicate-of))
              :unset-superseded (-> acc (dissoc :superseded-by)
                                       (assoc  :unsuperseded-by? true
                                               :unsuperseded-by-mid target-message-id))
              :set-supersedes   (-> acc (assoc  :supersedes target-message-id)
                                       (dissoc :unsupersedes? :unsupersedes-mid))
              :unset-supersedes (-> acc (dissoc :supersedes)
                                       (assoc  :unsupersedes? true
                                               :unsupersedes-mid target-message-id))
              :set-duplicate    (-> acc (assoc  :duplicate-of target-message-id)
                                       (dissoc :unduplicate-of? :unduplicate-of-mid
                                               :superseded-by))
              :unset-duplicate  (-> acc (dissoc :duplicate-of)
                                       (assoc  :unduplicate-of? true
                                               :unduplicate-of-mid target-message-id))
              :set-related      (-> acc
                                    (update :related-to-set   (fnil conj #{}) target-message-id)
                                    (update :related-to-unset (fnil disj #{}) target-message-id))
              :unset-related    (-> acc
                                    (update :related-to-unset (fnil conj #{}) target-message-id)
                                    (update :related-to-set   (fnil disj #{}) target-message-id))))
          {:set {} :unset #{}}
          lines))

;; ---------------------------------------------------------------------------
;; Vote detection (pure)
;; ---------------------------------------------------------------------------

;; A vote token stands alone: it ends the line, or is followed by
;; whitespace, or by sentence punctuation that itself ends the word.
;; This keeps code and markup from voting: "(foo -1))", "1-\nu", or the
;; "+1,7" of a hunk header.
(def ^:private vote-end "(?=$|\\s|[.,!?;:]+(?:\\s|$))")

(def vote-up-pattern   (re-pattern (str "(?m)(?:^|\\s)(?:\\+1|1\\+)" vote-end)))
(def vote-down-pattern (re-pattern (str "(?m)(?:^|\\s)(?:-1|1-)" vote-end)))
(def vote-null-pattern (re-pattern (str "(?m)(?:^|\\s)(?:\\+0|0\\+|-0|0-)" vote-end)))

(defn- unquoted
  "Body text up to the first pasted patch, with quoted lines (starting
  with \">\") removed.  Vote patterns accept a whitespace anchor, so
  without this a quoted \"> +1\" would count -- and, tested before
  :down, could even invert the polarity of the sender's actual vote.
  A pasted patch is cut off for the same reason: \"@@ -1 +1 @@\" is a
  hunk header, not two votes."
  [s]
  (->> (common/lines-before-patch s)
       (remove #(str/starts-with? % ">"))
       (str/join "\n")))

(defn detect-vote [body-text]
  (when body-text
    (let [text (unquoted body-text)]
      (cond
        (re-find vote-up-pattern text)   :up
        (re-find vote-down-pattern text) :down
        (re-find vote-null-pattern text) :null))))

(defn vote-tx
  "Pure: the transaction map recording `vote` for the voter, or nil
  when it matches `current` (a no-op revote).  One entity per voter
  per report: a revote carries the `existing` entity id explicitly --
  no upsert through the unique attr at transact time."
  [{:keys [vote-key report-eid email-eid voter-addr existing current vote]}]
  (when (not= current vote)
    (if existing
      {:db/id       existing
       :vote/email  email-eid
       :vote/value  vote}
      {:vote/key    vote-key
       :vote/report report-eid
       :vote/email  email-eid
       :vote/value  vote
       :vote/voter  voter-addr})))

;; ---------------------------------------------------------------------------
;; Command application (effectful)
;; ---------------------------------------------------------------------------

(defn- ref-eid [v] (if (map? v) (:db/id v) v))

(defn- apply-vote!
  "Record a pre-detected `vote` (caller runs `detect-vote`); the tx
  itself is built by the pure `vote-tx` (last vote wins)."
  [conn report-eid from-addr vote email delivery source-cfg]
  (if-not (common/sent-via-source-channel? delivery source-cfg)
    (log/info "Vote ignored (private email on public source)" from-addr)
    (let [db         (d/db conn)
          report-mid (:report/message-id (d/entity db report-eid))
          ;; Lowercase so Bob@X.org and bob@x.org count as one voter;
          ;; keyed on the mid hash (unique attr, raw mids unbounded).
          addr       (some-> from-addr str/lower-case)
          vote-key   (str (common/mid-hash report-mid) ":" addr)
          existing   (d/entid db [:vote/key vote-key])
          current    (when existing
                       (:vote/value (d/pull db [:vote/value] existing)))]
      (when-let [tx (vote-tx {:vote-key   vote-key
                              :report-eid report-eid
                              :email-eid  (:db/id email)
                              :voter-addr addr
                              :existing   existing
                              :current    current
                              :vote       vote})]
        (d/transact! conn [tx])
        (tracking/bump-report-updated! conn report-eid)
        (log/info (cond-> (str "Vote " (case vote :up "+1" :down "-1" "0")
                               " by " from-addr)
                    existing (str " (replaces previous vote)")))))))

(defn- build-unset-tx
  "Build retraction datoms for unsetting attributes and their address attrs."
  [report-eid current attrs]
  (into []
        (mapcat (fn [attr]
                  (let [cur      (get current attr)
                        addr-cur (get current (address-attrs attr))]
                    (cond-> []
                      cur      (conj [:db/retract report-eid attr (ref-eid cur)])
                      addr-cur (conj [:db/retract report-eid (address-attrs attr) addr-cur])))))
        attrs))

(defn- build-line-set-tx
  "Build assertion datoms for setting attributes via -by lines.
  Points the attr to the real email and stores the designated address
  in its lowercased form so downstream comparisons against
  :email/author-address are case-insensitive."
  [report-eid email-eid set-map]
  (into []
        (mapcat (fn [[attr addr]]
                  [[:db/add report-eid attr email-eid]
                   [:db/add report-eid (address-attrs attr) (str/lower-case addr)]]))
        set-map))

(defn build-word-tx
  "Build transaction data for bareword detection results.
  `current` is the report's current state (pulled with
  `proxy-state-attrs`).  The `-address` cache is stored lowercased
  so downstream comparisons against :email/author-address are
  case-insensitive.
  Returns [tx-data new-sets] or nil if nothing to do."
  [report-eid word-result email-eid from-addr current]
  (let [close-reason (:report/close-reason word-result)
        ref-result   (dissoc word-result :report/close-reason)
        new-sets     (into {} (remove (fn [[k _]] (get current k))) ref-result)
        addr-lc      (some-> from-addr str/lower-case)
        all-tx       (cond-> (when (seq new-sets)
                               (cond-> [(into {:db/id report-eid} (map (fn [[k _]] [k email-eid])) new-sets)]
                                 ;; No From: address: skip the -address
                                 ;; datoms, datalevin rejects nil values.
                                 addr-lc
                                 (into (map (fn [[k _]] [:db/add report-eid (address-attrs k) addr-lc]))
                                       new-sets)))
                       (and close-reason (:report/closed new-sets))
                       (conj [:db/add report-eid :report/close-reason close-reason]))]
    (when (seq all-tx) [(vec all-tx) new-sets close-reason])))

(defn apply-words! [conn report-eid word-result email-eid email-mid from-addr source-cfg]
  (when word-result
    (let [db      (d/db conn)
          current (d/pull db (conj proxy-state-attrs :report/type) report-eid)
          rtype   (:report/type current)]
      (when-let [[all-tx new-sets close-reason]
                 (build-word-tx report-eid word-result email-eid from-addr current)]
        (d/transact! conn all-tx)
        (tracking/bump-report-updated! conn report-eid)
        (log/info (str/join ", " (cond-> (mapv (comp name key) new-sets)
                                   close-reason (conj (str "close-reason:" (name close-reason)))))
                  (str "(by " email-mid ")"))
        ;; Propagate bareword-driven closure of a patch to the
        ;; bugs/requests it resolves (no successor here), as the
        ;; registry's patch-closure-effects says for the reason.
        (when (and (= :patch rtype) close-reason (:report/closed new-sets)
                   (rel/closure-propagates? close-reason source-cfg))
          (rel/propagate-patch-closure! conn report-eid email-eid
                                        close-reason nil))))))

(def ^:private line-pull-pattern
  ;; Proxy-state attrs as bare refs (setter address comes from their
  ;; `-address` cache); the other ref attrs pull :email/author-address
  ;; so scope-permits? needs no second query.  Superseded-by lives in
  ;; :rel/*, not here.
  (-> proxy-state-attrs
      (into (vals address-attrs))
      (into [:report/close-reason
             :report/type
             {:report/topic         [:db/id :email/author-address]}
             :report/topic-value
             {:report/deadline      [:db/id :email/author-address]}
             :report/deadline-value
             {:report/expiry        [:db/id :email/author-address]}
             :report/expiry-value])))

(defn- set-ref-value-tx
  "Datoms to set the pose-email ref and the paired value in one shot.
  `attr` must be a key of `setter-ref-attrs` with a non-nil paired
  value attr."
  [report-eid email-eid attr value]
  [[:db/add report-eid attr email-eid]
   [:db/add report-eid (setter-ref-attrs attr) value]])

(defn- retract-ref-value-tx
  "Datoms to retract the pose-email ref and the paired value from
  `current`.  Skips the pair when the current value is absent."
  [report-eid current attr]
  (let [value-attr (setter-ref-attrs attr)
        ref-cur    (get current attr)
        val-cur    (get current value-attr)]
    (cond-> []
      ref-cur (conj [:db/retract report-eid attr (ref-eid ref-cur)])
      val-cur (conj [:db/retract report-eid value-attr val-cur]))))

(def ^:private paired-line-attrs
  "Directives that share the same {pose-email ref + paired `-value` scalar}
  tx shape.  Each row maps [resolved-set-key resolved-unset-key attr]:
    - set-key   -- value in the resolved map that triggers an assertion
    - unset-key -- flag in the resolved map that triggers a retraction
    - attr      -- report attribute the pair targets"
  [[:deadline :undeadline? :report/deadline]
   [:expiry   :unexpiry?   :report/expiry]])

(defn- build-paired-line-tx
  "Apply every set/unset from `paired-line-attrs` to `tx`, reading
  the value/flag pair from `resolved`."
  [tx report-eid email-eid current resolved]
  (reduce (fn [tx [set-k unset-k attr]]
            (cond-> tx
              (get resolved set-k)
              (into (set-ref-value-tx report-eid email-eid attr (get resolved set-k)))
              (get resolved unset-k)
              (into (retract-ref-value-tx report-eid current attr))))
          tx paired-line-attrs))

(defn- build-topics-tx
  "Datoms for the topic edits in `resolved` (:topics ops and/or
  :untopic?), folded over the report's current topics.  Empty when
  nothing was asked or the fold lands on the current value."
  [report-eid email-eid current {:keys [topics untopic?]}]
  (let [old (:report/topic-value current)
        new (apply-topic-ops (when-not untopic? old) topics)]
    (cond
      (= old new) []
      new         (set-ref-value-tx report-eid email-eid :report/topic new)
      :else       (retract-ref-value-tx report-eid current :report/topic))))

(defn- close-with-reason-tx
  "Tx datoms to close `report-eid` with `close-reason`.  The relation
  pose (:supersedes / :duplicates plus :related-to) is done separately
  by `apply-lines!` via bone.relations."
  [report-eid email-eid from-addr close-reason]
  [[:db/add report-eid :report/closed email-eid]
   [:db/add report-eid :report/closed-address from-addr]
   [:db/add report-eid :report/close-reason close-reason]])

(defn- reopen-tx
  "Tx datoms to undo a close: reopen the report and clear the close
  reason.  The matching relation retract is done separately by the
  callers."
  [report-eid current]
  (cond-> []
    (:report/closed current)
    (conj [:db/retract report-eid :report/closed
           (ref-eid (:report/closed current))])
    (:report/closed-address current)
    (conj [:db/retract report-eid :report/closed-address
           (:report/closed-address current)])
    (:report/close-reason current)
    (conj [:db/retract report-eid :report/close-reason
           (:report/close-reason current)])))

(def ^:private close-state-pull-pattern
  [:report/closed :report/closed-address :report/close-reason])

(defn- reopen-report!
  "Pull `report-eid`'s close state and transact a reopen iff it is
  closed.  Returns true when a reopen actually ran.  Used in the
  closure-relation flip and clear paths, where the report to reopen
  may differ from the email's anchor report."
  [conn report-eid]
  (let [pulled (d/pull (d/db conn) close-state-pull-pattern report-eid)
        tx     (reopen-tx report-eid pulled)]
    (when (seq tx)
      (d/transact! conn tx)
      true)))

(defn build-lines-tx
  "Build attribute-level transaction data from resolved commands and
  current report state.  Returns the tx vector (may be empty).
  Closure-relation effects (Superseded-by / Supersedes / Duplicate-of
  posing, close/reopen) are handled separately by `apply-lines!`."
  [report-eid email-eid resolved current]
  (let [{:keys [set unset]} resolved]
    (-> []
        (into (build-line-set-tx report-eid email-eid set))
        (cond-> (and (contains? set :report/closed)
                     (not (:report/close-reason current)))
          (conj [:db/add report-eid :report/close-reason :resolved]))
        (into (build-unset-tx report-eid current unset))
        (cond-> (and (contains? unset :report/closed) (:report/close-reason current))
          (conj [:db/retract report-eid :report/close-reason (:report/close-reason current)]))
        (build-paired-line-tx report-eid email-eid current resolved)
        (into (build-topics-tx report-eid email-eid current resolved)))))

(defn describe-lines
  "Build a human-readable summary of applied colon-line commands."
  [resolved]
  (let [{:keys [set unset deadline undeadline? expiry unexpiry?
                topics untopic?
                superseded-by unsuperseded-by? unsuperseded-by-mid
                supersedes    unsupersedes?    unsupersedes-mid
                duplicate-of  unduplicate-of?  unduplicate-of-mid
                related-to-set related-to-unset]} resolved]
    (str/join
     ", "
     (concat (map (fn [[attr addr]] (str (name attr) " -> " addr)) set)
             (map #(str "un-" (name %)) unset)
             (keep identity
                   [(when deadline         (str "deadline " deadline))
                    (when undeadline?      "no deadline")
                    (when expiry           (str "expiry " expiry))
                    (when unexpiry?        "no expiry")
                    (when untopic?         "no topics")
                    (when (seq topics)     (str "topics:" (format-topic-ops topics)))
                    (when superseded-by    (str "superseded-by:" superseded-by))
                    (when unsuperseded-by? (str "not superseded-by:" unsuperseded-by-mid))
                    (when supersedes       (str "supersedes:" supersedes))
                    (when unsupersedes?    (str "not supersedes:" unsupersedes-mid))
                    (when duplicate-of     (str "duplicate-of:" duplicate-of))
                    (when unduplicate-of?  (str "not duplicate-of:" unduplicate-of-mid))])
             (map #(str "related-to:" %) related-to-set)
             (map #(str "not-related-to:" %) related-to-unset)))))

(defn- setter-address
  "Return the address credited as the setter of `attr` on `current`.
  For proxy-capable state attrs, reads the `-address` cache (which
  captures the designated setter in the `-by` case).  For all other
  setter-tracked attrs, follows the email ref and reads the pose
  email's :email/author-address."
  [current attr]
  (or (get current (address-attrs attr))
      (:email/author-address (get current attr))))

(defn- scope-permits?
  "True when a command scope permits `from-addr` to act on `attr`:
  :user = anyone, :maintainer = any maintainer,
  :setter-or-maintainer = the address that set `attr` (compared
  case-insensitively) or any maintainer.  `current-d` is a delay of
  the report's current state, only forced in the setter branch.
  Unknown scopes are rejected with a warning."
  [scope attr from-addr is-maintainer? current-d]
  (case scope
    :user                 true
    :setter-or-maintainer (or (boolean is-maintainer?)
                              (when-let [setter (setter-address @current-d attr)]
                                (and from-addr
                                     (= (str/lower-case setter)
                                        (str/lower-case from-addr)))))
    :maintainer           (boolean is-maintainer?)
    (do (log/warn "Unknown command scope on line:" scope)
        false)))

(defn- describe-denied-line
  "Rebuild a short, human-readable form of a parsed colon-line command
  for use in failure records and logs.  Dates are formatted as ISO
  (yyyy-MM-dd) so the failure record stays readable when rendered
  verbatim in a notification email.  Falls back to the :syntax of the
  looked-up command when the command carries no parameter."
  [{:keys [id action email-address date topics target-message-id]}]
  (let [syntax (:syntax (get commands-by-id id))]
    (case action
      :set              (str syntax ": " email-address)
      :set-deadline     (str syntax ": " (common/format-date-iso date))
      :set-expiry       (str syntax ": " (common/format-date-iso date))
      :set-topics       (str syntax ": " (format-topic-ops topics))
      :set-superseded   (str syntax ": " target-message-id)
      :set-supersedes   (str syntax ": " target-message-id)
      :set-duplicate    (str syntax ": " target-message-id)
      :set-related      (str syntax ": " target-message-id)
      :unset-related    (str syntax ": " target-message-id)
      syntax)))

(defn partition-lines-by-scope
  "Pure decision behind `filter-permitted-lines`: split the `line-pred`
  subset of `lines` into {:allowed [...] :denied [...]} by whether the
  effective scope permits `from-addr` to act (`current-d` as in
  `scope-permits?` -- a realized snapshot makes this side-effect
  free)."
  [lines current-d from-addr is-maintainer? line-pred]
  (let [{allowed true denied false}
        (group-by (fn [{:keys [scope attr]}]
                    (boolean (scope-permits? scope attr from-addr
                                             is-maintainer? current-d)))
                  (filterv line-pred lines))]
    {:allowed (vec allowed) :denied (vec denied)}))

(defn- filter-permitted-lines
  "Effectful shell over `partition-lines-by-scope`: with a non-nil
  `failure-ctx`, each denied line is recorded as an
  :insufficient-scope failure (audience :maintainers); the allowed
  lines are returned."
  [lines current-d from-addr is-maintainer? line-pred failure-ctx]
  (let [{:keys [allowed denied]}
        (partition-lines-by-scope lines current-d from-addr
                                  is-maintainer? line-pred)]
    (when failure-ctx
      (doseq [line denied]
        (record-failure! (assoc failure-ctx
                                :reason    :insufficient-scope
                                :audience  :maintainers
                                :command   (describe-denied-line line)))))
    allowed))

(defn- report-eid-by-mid
  "Report eid for `target-mid`, matching the root or any thread
  descendant (parity with digest/reports-by-hash), or nil.
  Resolution via bone.lookup, descendant join eid-bound."
  [db target-mid]
  (let [h (common/mid-hash target-mid)]
    (or (lookup/report-eid-by-hash db h)
        (when-let [e (lookup/email-eid-by-hash db h)]
          (d/q '[:find ?r . :in $ ?e :where [?r :report/descendants ?e]]
               db e)))))

(defn- resolve-target
  "Look up the target report-eid for a relation command (Superseded-by:
  or Duplicate-of:).  Returns {:target-eid :target-type :valid?} where
  :valid? is true iff the target exists AND the type constraint passes
  for `kind`.  A `target-mid` that resolves to a descendant of a report
  resolves to the containing report (parity with threading)."
  [db kind report-eid source-type target-mid]
  (let [target-eid  (report-eid-by-mid db target-mid)
        target-type (when target-eid
                      (:report/type (d/pull db [:report/type] target-eid)))]
    {:target-eid  target-eid
     :target-type target-type
     :valid?      (and target-eid
                       (rel/valid-pose? kind report-eid target-eid
                                        source-type target-type))}))

(defn- record-target-failures!
  "Record a failure when a relation command's target lookup or
  validation didn't pan out.  Distinguishes three modes:
  - :unknown-target -- mid was given but no report matches.
  - :self-loop      -- target resolves to the current report itself
                        (a no-op self-reference, common when a new
                        bug filed as a reply names its own thread root).
  - :type-mismatch  -- target exists but the type constraint fails."
  [failure-ctx syntax target-mid target-eid valid? report-eid]
  (when-let [reason (and failure-ctx
                         (cond
                           (and target-mid (nil? target-eid))         :unknown-target
                           (and target-eid (= target-eid report-eid)) :self-loop
                           (and target-eid (not valid?))              :type-mismatch))]
    (record-failure! (assoc failure-ctx
                            :reason   reason
                            :audience :author
                            :command  (str syntax ": " target-mid)))))

(defn- apply-related-to!
  "Pose / retract :related-to relations from a resolved commands map.
  Independent of report closure state; called from both `apply-lines!`
  (open path) and `try-unclosed!` (closed path).  Records failures
  for unknown targets and self-loops.

  Target mids resolve via `report-eid-by-mid` -- root or descendant --
  so a mid pointing at any email in a report's thread reaches that
  report (parity with threading)."
  [conn report-eid resolved email-eid from-addr failure-ctx]
  (let [db        (d/db conn)
        to-pose   (set (:related-to-set resolved))
        to-clear  (set (:related-to-unset resolved))
        posed-at  (Date.)]
    (doseq [mid to-pose]
      (let [target-eid (report-eid-by-mid db mid)]
        (cond
          (nil? target-eid)
          (record-target-failures! failure-ctx "Related-to" mid nil nil report-eid)
          (= report-eid target-eid)
          (do (log/warn (str "Related-to: " mid
                             " -- targets the same report (self-loop) -- ignored"))
              (record-target-failures! failure-ctx "Related-to" mid
                                       target-eid nil report-eid))
          :else
          (do (rel/pose-if-absent! conn {:from-eid  report-eid
                                         :to-eid    target-eid
                                         :kind      :related-to
                                         :setter    from-addr :email-eid email-eid
                                         :posed-at  posed-at})
              (tracking/bump-report-updated! conn target-eid)
              (log/info "Related-to:" mid "(by" from-addr ")")))))
    (doseq [mid to-clear]
      (let [target-eid (report-eid-by-mid db mid)]
        (if (nil? target-eid)
          ;; Same failure as the set path: an unknown target on the
          ;; unset must not be silently dropped.
          (record-target-failures! failure-ctx "Not related-to" mid nil nil report-eid)
          (when (rel/retract-pair! conn report-eid :related-to
                                   target-eid email-eid)
            (tracking/bump-report-updated! conn target-eid)
            (log/info "Not related-to:" mid "(by" from-addr ")")))))))

(defn- active-pair?
  "True when an active relation of `kind` exists from `from-eid` to
  `to-eid`.  Resolution goes through :rel/id via entid/pull -- the
  same path as `rel/retract-pair!` -- so a positive answer here
  guarantees the retract will find its target."
  [db from-eid kind to-eid]
  (boolean
   (some (fn [rid]
           (when-let [e (d/entid db [:rel/id rid])]
             (:rel/active? (d/pull db [:rel/active?] e))))
         (rel/paired-relation-ids kind from-eid to-eid))))

(defn- relation-setters-as-pull
  "Build a partial pull map exposing relation setters under :setter-attr
  so `scope-permits?` can resolve :setter-or-maintainer on relation
  unset lines.  `rows` is a seq carrying :kind, :role and
  :setter-attr.

  Batches the per-row d/q calls into at most two queries (one per role)
  to avoid N+1 lookups when several rows share a role."
  [db report-eid rows]
  (let [by-role      (group-by :role rows)
        from-kinds   (some->> (get by-role :current-as-from) seq (map :kind) vec)
        to-kinds     (some->> (get by-role :current-as-to) seq (map :kind) vec)
        from-setters (when from-kinds
                       (into {} (d/q '[:find ?kind ?setter
                                       :in $ ?from [?kind ...]
                                       :where
                                       [?e :rel/from ?from]
                                       [?e :rel/kind ?kind]
                                       [?e :rel/active? true]
                                       [?e :rel/setter ?setter]]
                                     db report-eid from-kinds)))
        to-setters   (when to-kinds
                       (into {} (d/q '[:find ?kind ?setter
                                       :in $ ?to [?kind ...]
                                       :where
                                       [?e :rel/to ?to]
                                       [?e :rel/kind ?kind]
                                       [?e :rel/active? true]
                                       [?e :rel/setter ?setter]]
                                     db report-eid to-kinds)))]
    (into {}
          (keep (fn [{:keys [kind role setter-attr]}]
                  (when-let [s (case role
                                 :current-as-from (get from-setters kind)
                                 :current-as-to   (get to-setters kind))]
                    [setter-attr {:email/author-address s}])))
          rows)))

;; closure-relation-rows: row schema consumed by `apply-lines!`.
;;   :kind          relation kind to pose
;;   :role          :current-as-from = current report is being closed
;;                  (Superseded-by:, Duplicate-of:); :current-as-to =
;;                  current report is the replacement (Supersedes:).
;;                  :rel/from is always the report being closed.
;;   :propagate     close-reason passed to propagate-patch-closure!
;;   :propagate-tgt true => pass the replacement eid as `successor-eid`
;;   :syntax        human-readable command name (failure logs)
;;   :mid-key       key in `resolved` holding the target message-id
;;   :unset-key     key in `resolved` holding the unset flag
;;   :unset-mid-key key in `resolved` holding the unset's message-id
;;   :setter-attr   pull-map key surfacing the relation's :rel/setter
;;                  for `scope-permits?`.  MUST be unique per row: a
;;                  chained report (supersedes X AND superseded by Y)
;;                  would otherwise get one setter overwritten by the
;;                  other.  Internal to the pull map, not schema attrs.

(def ^:private closure-relation-rows
  "Specs for command-driven closure relations (Superseded-by /
  Supersedes / Duplicate-of)."
  [{:kind :supersedes :role :current-as-from
    :propagate :superseded :propagate-tgt true
    :syntax "Superseded-by"
    :mid-key :superseded-by :unset-key :unsuperseded-by? :unset-mid-key :unsuperseded-by-mid
    :setter-attr :rel/supersedes-from}
   {:kind :supersedes :role :current-as-to
    :propagate :superseded :propagate-tgt true
    :syntax "Supersedes"
    :mid-key :supersedes :unset-key :unsupersedes? :unset-mid-key :unsupersedes-mid
    :setter-attr :rel/supersedes-to}
   {:kind :duplicates :role :current-as-from
    :propagate :canceled :propagate-tgt false
    :syntax "Duplicate-of"
    :mid-key :duplicate-of :unset-key :unduplicate-of? :unset-mid-key :unduplicate-of-mid
    :setter-attr :rel/duplicates-from}])

(def ^:private closure-kinds
  "Relation kinds that drive a report closure.  Derived from
  `closure-relation-rows` so replacement (`apply-closure-set-row!`)
  and undo (`try-unclosed!`) stay in lockstep when a kind is added."
  (into [] (comp (map :kind) (distinct)) closure-relation-rows))

(defn- compute-closure-rows
  "Enrich `closure-relation-rows` with per-row decisions derived from
  `resolved` and current DB state.  Each row gains:
    :target-mid       -- string from `resolved`'s mid-key (or nil)
    :resolved         -- {:target-eid :target-type :valid?} from `resolve-target`
    :pose-from        -- eid that becomes :rel/from on the pose (= the
                         report being closed; either current or target
                         depending on role)
    :pose-to          -- eid that becomes :rel/to on the pose (the replacement)
    :unset-target-mid -- string from `resolved`'s unset-mid-key (or nil)
    :unset-target-eid -- eid the unset's mid resolves to (or nil)
    :clear-now?       -- true when an explicit unset command names a
                         report holding an active `kind` relation with
                         the current one, in the role's direction.  A
                         mismatch (or absent active relation) is a
                         no-op so other relations of the same kind --
                         including siblings sharing this endpoint --
                         are not collateral damage."
  [db report-eid source-type resolved]
  (mapv (fn [{:keys [kind role unset-key unset-mid-key mid-key] :as row}]
          (let [target-mid (get resolved mid-key)
                r          (resolve-target db kind report-eid
                                            source-type target-mid)
                tgt        (:target-eid r)
                [pose-from pose-to] (case role
                                      :current-as-from [report-eid tgt]
                                      :current-as-to   [tgt report-eid])
                unset-target-mid (get resolved unset-mid-key)
                unset-target-eid (when unset-target-mid
                                   (report-eid-by-mid db unset-target-mid))
                ;; :rel/from is always the closed report: current for
                ;; :current-as-from, the unset target for :current-as-to.
                [clear-from clear-to] (case role
                                        :current-as-from [report-eid unset-target-eid]
                                        :current-as-to   [unset-target-eid report-eid])]
            (assoc row
                   :target-mid       target-mid
                   :resolved         r
                   :pose-from        pose-from
                   :pose-to          pose-to
                   :unset-target-mid unset-target-mid
                   :unset-target-eid unset-target-eid
                   :clear-now?       (and (boolean (get resolved unset-key))
                                          (some? unset-target-eid)
                                          (active-pair? db clear-from kind clear-to)))))
        closure-relation-rows))

(defn- apply-closure-set-row!
  "Process one valid closure-relation set command.  Steps:
  1. Last-write-wins flip: if a relation of `kind` is active in the
     reversed direction, retract its :supersedes pair (the :related-to
     companion is symmetric and stays active -- the two reports remain
     related either way) and reopen pose-to (which was the :rel/from
     of the inverse, hence previously closed).
  2. Replacement: retract any other active closure relation going out
     of pose-from (a report has one superseder or duplicate target at
     a time; a new pose on an already-closed report replaces it).  The
     old :related-to companion stays active.
  3. Close pose-from with the row's propagate close-reason.
  4. Pose the new closure relation + :related-to companion.
  5. Propagate the patch closure when pose-from is a patch."
  [conn {:keys [kind target-mid pose-from pose-to
                propagate propagate-tgt]}
   email-eid from-addr posed-at source-type]
  (when (rel/active-inverse-relation (d/db conn) pose-from pose-to kind)
    (rel/retract-pair! conn pose-to kind pose-from email-eid)
    (reopen-report! conn pose-to)
    (tracking/bump-report-updated! conn pose-to))
  (doseq [k     closure-kinds
          :let  [stale (->> (rel/active-targets (d/db conn) pose-from k)
                            (remove #(and (= k kind) (= % pose-to))))]
          :when (seq stale)]
    (rel/retract-by-from! conn pose-from k email-eid)
    (doseq [prev stale]
      (tracking/bump-report-updated! conn prev)))
  (d/transact! conn (close-with-reason-tx pose-from email-eid from-addr propagate))
  (let [opts {:from-eid pose-from :to-eid pose-to
              :setter from-addr :email-eid email-eid
              :posed-at posed-at}]
    (rel/pose-if-absent! conn (assoc opts :kind kind :value target-mid))
    (rel/pose-if-absent! conn (assoc opts :kind :related-to)))
  (tracking/bump-report-updated! conn pose-from)
  (tracking/bump-report-updated! conn pose-to)
  (when (= :patch source-type)
    (rel/propagate-patch-closure!
     conn pose-from email-eid
     propagate (when propagate-tgt pose-to))))

(defn- apply-closure-clear-row!
  "Process one closure-relation unset command that has a matching
  active relation (:clear-now?).  Retracts exactly the named pair --
  the `kind` relation between the current report and the unset target
  -- plus its :related-to companion, then reopens the previously
  closed side (:rel/from).  Targeted on purpose: several reports may
  hold a `kind` relation with the same endpoint (e.g. B and C both
  superseded by A), and clearing one must not touch the others."
  [conn report-eid {:keys [kind role unset-target-eid]} email-eid]
  (let [[closed-eid other-eid] (case role
                                 :current-as-from [report-eid unset-target-eid]
                                 :current-as-to   [unset-target-eid report-eid])]
    (rel/retract-pair! conn closed-eid kind other-eid email-eid)
    (rel/retract-pair! conn closed-eid :related-to other-eid email-eid)
    (reopen-report! conn closed-eid)
    (tracking/bump-report-updated! conn closed-eid)
    (tracking/bump-report-updated! conn other-eid)))

(defn- line-state
  "The report's current values for the line commands, relation setters
  surfaced under their :setter-attr so the scope check on
  :unsuperseded-by / :unsupersedes / :unduplicate-of works."
  [db report-eid]
  (merge (d/pull db line-pull-pattern report-eid)
         (relation-setters-as-pull db report-eid closure-relation-rows)))

(defn- propagate-closed-by!
  "Closing a patch via `Closed-by:` must propagate to the bugs/requests
  it resolves, exactly like the bareword `Closed.` path in
  `apply-words!`: a :resolved closure, under the same :patch-triggers?
  gate."
  [conn report-eid email-eid source-type resolved source-cfg]
  (when (and (= :patch source-type)
             (contains? (:set resolved) :report/closed)
             (rel/closure-propagates? :resolved source-cfg))
    (rel/propagate-patch-closure! conn report-eid email-eid :resolved nil)))

(defn- record-row-failures!
  "Record and log what a closure `row` could not do: an unknown,
  self-looping or type-mismatched target on the set side, an unknown
  mid on the unset side."
  [failure-ctx report-eid source-type
   {:keys [resolved syntax target-mid unset-target-mid unset-target-eid]}]
  (let [tgt-eid (:target-eid resolved)
        valid?  (:valid? resolved)]
    (record-target-failures! failure-ctx syntax target-mid tgt-eid valid? report-eid)
    ;; Unset naming an unknown mid: report :unknown-target like the set
    ;; side, instead of a silent no-op.
    (when (and unset-target-mid (nil? unset-target-eid))
      (record-target-failures! failure-ctx (str "Not " (str/lower-case syntax))
                               unset-target-mid nil nil report-eid))
    (when (and tgt-eid (not valid?))
      (if (= tgt-eid report-eid)
        (log/warn (str syntax ": " target-mid
                       " -- targets the same report (self-loop) -- ignored"))
        (log/warn (str syntax ": type mismatch -- source")
                  source-type "vs target" (:target-type resolved))))))

(defn apply-lines!
  "Apply the colon-line commands `lines` to the report of `ctx`, the
  command context of `apply-commands!`: scope filter, attribute
  transaction, closure relations, failures, related-to."
  [{:keys [conn report-eid email-eid from-addr is-maintainer? failure-ctx source-cfg]}
   lines]
  (let [db         (d/db conn)
        current-d  (delay (line-state db report-eid))
        permitted  (filter-permitted-lines lines current-d from-addr
                                           is-maintainer? (constantly true)
                                           failure-ctx)]
    (when (seq permitted)
      (let [current     @current-d
            resolved    (resolve-commands permitted)
            source-type (:report/type current)
            rows        (compute-closure-rows db report-eid source-type resolved)
            valid-rows  (filterv (comp :valid? :resolved) rows)
            clear-rows  (filterv :clear-now? rows)
            attr-tx     (build-lines-tx report-eid email-eid resolved current)
            posed-at    (Date.)
            did-work?   (or (seq attr-tx) (seq valid-rows) (seq clear-rows))]
        (when (seq attr-tx)
          (d/transact! conn attr-tx)
          (propagate-closed-by! conn report-eid email-eid source-type resolved source-cfg))
        (doseq [row valid-rows]
          (apply-closure-set-row! conn row email-eid from-addr posed-at source-type))
        (doseq [row clear-rows]
          (apply-closure-clear-row! conn report-eid row email-eid))
        ;; No per-target bump here: apply-closure-set-row! and
        ;; apply-closure-clear-row! already bump both parties of the rows
        ;; they transact, and bumping invalid rows' targets (nothing
        ;; transacted) would trigger spurious incremental re-exports.
        (when did-work?
          (tracking/bump-report-updated! conn report-eid)
          (log/info "Commands:"
                    (describe-lines resolved)
                    (str "(by " from-addr ")")))
        (doseq [row rows]
          (record-row-failures! failure-ctx report-eid source-type row))
        (apply-related-to! conn report-eid resolved email-eid from-addr failure-ctx)))))

(defn- unpropagate-closure!
  "Undo elsewhere what closing `report-eid` for `close-reason` had
  propagated, when `Not closed.` (sent by `email-eid`) retracts a
  closure the registry marks `:undo :reopen`: reopen the bugs/requests
  it resolves and the upthread revisions it retired, as long as
  `closer-eid`, its closing email, is still what closed them -- one
  closed since by another email stays -- and retract the :supersedes
  and :related-to that email posed on the revisions.  Credits moved by
  a :canceled or :superseded closure are not restored.  Returns the
  eids reopened."
  [conn report-eid close-reason closer-eid email-eid]
  (when (and closer-eid
             (= :reopen (:undo (get patch-closure-effects close-reason))))
    (let [db         (d/db conn)
          closed-by? (fn [eid]
                       (= closer-eid (some-> (d/pull db [{:report/closed [:db/id]}] eid)
                                             :report/closed :db/id)))
          bugs       (filterv closed-by? (rel/active-targets db report-eid :resolves))
          revisions  (filterv #(and (closed-by? %)
                                    (rel/posed-by? db % :supersedes report-eid closer-eid))
                              (rel/active-targets db report-eid :superseded-by))]
      (doseq [bug bugs]
        (reopen-report! conn bug))
      (doseq [rev revisions]
        (reopen-report! conn rev)
        (rel/retract-pair! conn rev :supersedes report-eid email-eid)
        (rel/retract-pair! conn rev :related-to report-eid email-eid))
      (let [reopened (into bugs revisions)]
        (when (seq reopened)
          (tracking/bump-report-updated! conn reopened)
          (log/info "Reopened with the patch:" (count bugs) "resolved report(s),"
                    (count revisions) "superseded revision(s)"))
        reopened))))

(defn- try-unclosed!
  "If a closed report has a Not closed line, retract the closure (and
  the relation if any).  `Not closed.` retracts whatever closure relation drove the closure, regardless of
  mid, and undoes what a :resolved closure had propagated
  (`unpropagate-closure!`).  Closure-relation commands (sets and
  explicit unsets) go through `apply-lines!` on closed reports too --
  see `apply-commands!`, whose command context `ctx` is."
  [{:keys [conn report-eid email-eid from-addr is-maintainer? failure-ctx]} lines]
  (let [db          (d/db conn)
        current-d   (delay (d/pull db close-state-pull-pattern report-eid))
        permitted   (filter-permitted-lines
                     lines current-d from-addr is-maintainer?
                     ;; On a closed report only reopening applies here;
                     ;; other :unset lines (Not urgent., ...) would be
                     ;; no-ops -- don't scope-check them into noisy
                     ;; :insufficient-scope failures.
                     (fn [{:keys [action attr]}]
                       (case action
                         :unset (= attr :report/closed)
                         (:set-related :unset-related) true
                         false))
                     failure-ctx)
        resolved    (resolve-commands permitted)
        unset-closed? (contains? (:unset resolved) :report/closed)]
    (apply-related-to! conn report-eid resolved email-eid from-addr failure-ctx)
    (when unset-closed?
      (let [current @current-d
            attr-tx (reopen-tx report-eid current)]
        (when (seq attr-tx)
          (d/transact! conn attr-tx)
          (unpropagate-closure! conn report-eid (:report/close-reason current)
                                (ref-eid (:report/closed current)) email-eid))
        ;; Retract whatever closure relation drove the closure (the
        ;; supersede/duplicate pose also added a :related-to audit
        ;; link; clear it so undo restores the prior state).
        (doseq [kind closure-kinds
                :let [targets (rel/active-targets db report-eid kind)]
                :when (seq targets)]
          (rel/retract-by-from! conn report-eid kind email-eid)
          (doseq [target targets]
            (rel/retract-pair! conn report-eid :related-to target email-eid)
            (tracking/bump-report-updated! conn target)))
        (tracking/bump-report-updated! conn report-eid)
        (log/info (str "Commands: not closed (by " from-addr ")"))))))

(defn- word-scope-permits?
  "Scope check for bareword commands: :user = anyone, :maintainer =
  maintainer only, :setter-or-maintainer = :user (the sender IS the
  setter; the validator rejects it on barewords, so this branch only
  covers unvalidated configs).  Unknown scopes are rejected with a
  warning."
  [scope is-maintainer?]
  (case scope
    :user                 true
    :setter-or-maintainer true
    :maintainer           (boolean is-maintainer?)
    (do (log/warn "Unknown command scope on bareword:" scope)
        false)))

(defn- describe-denied-word
  "Short, human-readable form of a bareword refused by scope -- always
  the canonical English command word (\"Closed.\", \"Acked.\", ...)
  derived from the command id.  Source-level word overrides aren't
  reflected: the goal is a stable label in failure logs, not a
  round-trip of the user's exact input."
  [attr]
  (some-> (attr->word-cmd attr) :id name str/capitalize (str ".")))

(defn partition-words-by-scope
  "Pure decision behind `command-plan`'s barewords: split `word-result`
  into {:allowed <word-map-or-nil> :denied [attr ...]} by each
  bareword's effective scope.  :report/close-reason is no bareword:
  it rides back onto a non-empty allowed map (build-word-tx only
  consumes it when :report/closed is set)."
  [word-result overrides is-maintainer?]
  (let [{allowed true denied false}
        (group-by (fn [[attr _]]
                    (let [cmd   (attr->word-cmd attr)
                          scope (or (:scope (get overrides (:id cmd))) (:scope cmd))]
                      (word-scope-permits? scope is-maintainer?)))
                  (dissoc word-result :report/close-reason))
        allowed-map (into {} allowed)]
    {:allowed (when (seq allowed-map)
                (cond-> allowed-map
                  (:report/close-reason word-result)
                  (assoc :report/close-reason (:report/close-reason word-result))))
     :denied  (mapv key denied)}))

(defn- record-denied-words!
  "Record each bareword of `denied` (attrs, from
  `partition-words-by-scope`) as an :insufficient-scope failure, with
  audience :maintainers so denied attempts surface to maintainer
  subscribers via the notification loop.  Nothing without a
  `failure-ctx`."
  [failure-ctx denied]
  (when failure-ctx
    (doseq [attr denied]
      (record-failure! (assoc failure-ctx
                              :reason   :insufficient-scope
                              :audience :maintainers
                              :command  (describe-denied-word attr))))))

;; Carrier-eligible commands: when a mail simultaneously creates a new
;; report AND carries one of these annotations, the annotation applies
;; to the new report rather than the thread parent.  The set is
;; restricted to relation annotations naming an explicit external mid
;; (Supersedes:, Related-to:): on a brand-new report there is nothing
;; to undo (no :unsupersedes), no one opens a fresh report to declare
;; it superseded (:superseded-by) or a duplicate (:duplicate-of), and
;; non-relation annotations (urgent/important/topic/...) almost always
;; target the thread, not the new report.

(def carrier-eligible-ids
  "Command ids that carry to a new report instead of the thread parent."
  #{:supersedes :related-to})

(def ^:private closure-command-ids
  "Ids of the closure-relation commands (sets and unsets).  They work
  on closed reports too -- a new closure replaces the previous one --
  so `apply-commands!` routes them through the regular `apply-lines!`
  path while the rest of a closed report's lines go to `try-unclosed!`."
  #{:superseded-by :unsuperseded-by
    :supersedes    :unsupersedes
    :duplicate-of  :unduplicate-of})

(defn- line-keeper
  "Predicate keeping the detected lines `line-filter` lets through,
  see `command-plan`."
  [line-filter]
  (case line-filter
    :carrier-only  #(contains? carrier-eligible-ids (:id %))
    :no-carrier    #(not (contains? carrier-eligible-ids (:id %)))
    :no-cross-refs #(not (contains? cross-ref-line-ids (:id %)))
    (constantly true)))

(defn command-plan
  "Pure: what `email` commands on `report`, a pull of :report/closed
  and the author of :report/email.  Returns
    :closed? -- the report is closed: barewords and votes are ignored
    :words   -- the allowed barewords (implicit `Acked. Owned.` of a
                reply shipping patch content included, gated by
                :patch-triggers? and report-type in #{:bug :request});
                a reporter cannot ack their own report
    :denied  -- the typed barewords refused by scope, to record as
                failures (an implicit one never is: the user did not
                type it)
    :lines   -- the colon-line commands, after `line-filter`, minus a
                reporter's `Acked-by:` of themselves
    :vote    -- the vote of an open request, when any.

  `line-filter`:
    nil            -- process every command.
    :carrier-only  -- ONLY `carrier-eligible-ids` lines (no words,
                      votes, implicit ack/own): the report-creating
                      reply applies Supersedes:/Related-to: to its own
                      report, the rest goes to the thread parent.
    :no-carrier    -- everything EXCEPT carrier lines (the matching
                      thread-parent call; avoids double application).
    :no-cross-refs -- everything EXCEPT `cross-ref-line-ids`
                      (cover-letter broadcast to a patch series;
                      closure relations still go through)."
  [report report-type email source-cfg is-maintainer? line-filter]
  (let [carrier-only?  (= :carrier-only line-filter)
        body-text      (common/email-body-text email)
        from-addr      (:email/author-address email)
        src-cmds       (build-source-commands source-cfg)
        overrides      (:overrides src-cmds)
        closed?        (some? (:report/closed report))
        reporter       (some-> report :report/email :email/author-address str/lower-case)
        self-ack?      (and from-addr reporter (= (str/lower-case from-addr) reporter))
        self-ack-line? (fn [d]
                         (and (= :set (:action d))
                              (= :report/acked (:attr d))
                              reporter
                              (= (some-> (:email-address d) str/lower-case) reporter)))
        ;; In :carrier-only mode we don't credit anyone on the brand-
        ;; new report -- words, votes, implicit ack/own all go to the
        ;; thread parent through the sibling :no-carrier call.
        body-words     (when-not carrier-only?
                         (detect-words report-type body-text src-cmds))
        implicit       (when (and (not carrier-only?)
                                  (contains? #{:bug :request} report-type)
                                  (common/patch-triggers? source-cfg)
                                  (:email/in-reply-to email)
                                  (detect/has-patch-content? email))
                         {:report/acked true :report/owned true})
        ;; Barewords are ignored on a closed report: skip them before
        ;; the scope check, so a no-op word records no failure either.
        typed          (when-not closed?
                         (partition-words-by-scope body-words overrides is-maintainer?))
        words          (when-not closed?
                         (cond-> (merge (:allowed (partition-words-by-scope
                                                   implicit overrides is-maintainer?))
                                        (:allowed typed))
                           self-ack? (dissoc :report/acked)))
        lines          (when body-text
                         (->> (detect-lines report-type body-text overrides
                                            (:email/date-sent email)
                                            (:line-patterns src-cmds))
                              (filter (line-keeper line-filter))
                              (remove self-ack-line?)
                              vec))]
    {:closed? closed?
     :words   words
     :denied  (:denied typed)
     :lines   lines
     :vote    (when (and (not closed?) (not carrier-only?)
                         (= :request report-type) from-addr)
                (detect-vote body-text))}))

(defn- apply-on-closed!
  "The `command-plan` of a closed report: its lines only.  Closure
  relations replace the previous one through `apply-lines!`, the rest
  may only reopen it, through `try-unclosed!`.  True when there was a
  line."
  [ctx {:keys [lines]}]
  (let [{rel-lines true, other-lines false}
        (group-by #(contains? closure-command-ids (:id %)) lines)]
    (when (seq other-lines)
      (try-unclosed! ctx other-lines))
    (when (seq rel-lines)
      (apply-lines! ctx rel-lines))
    (boolean (seq lines))))

(defn- apply-on-open!
  "The `command-plan` of an open report: vote, barewords, then lines.
  True when there was a command."
  [{:keys [conn report-eid email email-eid from-addr delivery source-cfg] :as ctx}
   {:keys [words lines vote]}]
  (let [voted? (when vote
                 (apply-vote! conn report-eid from-addr vote email delivery source-cfg)
                 true)]
    (apply-words! conn report-eid words email-eid (:email/message-id email) from-addr
                  source-cfg)
    (apply-lines! ctx lines)
    (boolean (or (seq words) (seq lines) voted?))))

(defn apply-commands!
  "Apply commands from `email` against `report-eid`, as `command-plan`
  reads them; true when a command was detected -- a line command
  counts even when every detected command is then refused by scope,
  so callers (digest) still record the sender as a participant on the
  source.  `line-filter` is `command-plan`'s.

  The appliers share one command context `ctx`: :conn, :report-eid,
  :email and :email-eid, :from-addr, :is-maintainer?, :failure-ctx
  (nil when nothing can be recorded), :source-cfg and :delivery."
  [conn report-eid report-type email source-map roles delivery line-filter]
  (let [from-addr  (:email/author-address email)
        email-date (:email/date-sent email)
        report     (d/pull (d/db conn)
                           [:report/message-id :report/closed
                            {:report/email [:email/author-address :email/source]}]
                           report-eid)
        src-name   (-> report :report/email :email/source)
        source-cfg (when-let [cfg (get source-map src-name)]
                     (periods/source-cfg-at-date cfg email-date))
        is-maint?  (common/maintainer? roles from-addr email-date)
        fail-ctx   (when (and from-addr src-name)
                     {:conn       conn
                      :source     src-name
                      :from-addr  from-addr
                      :email-date email-date
                      :email-eid  (:db/id email)
                      :report-eid report-eid})
        ctx        {:conn           conn
                    :report-eid     report-eid
                    :email          email
                    :email-eid      (:db/id email)
                    :from-addr      from-addr
                    :is-maintainer? is-maint?
                    :failure-ctx    fail-ctx
                    :source-cfg     source-cfg
                    :delivery       delivery}
        {:keys [closed? denied] :as plan}
        (command-plan report report-type email source-cfg is-maint? line-filter)]
    (record-denied-words! fail-ctx denied)
    (if closed?
      (apply-on-closed! ctx plan)
      (apply-on-open! ctx plan))))
