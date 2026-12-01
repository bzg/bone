#!/usr/bin/env bb

;; bone-export.clj -- Export BONE reports per source.
;;
;; Each source gets its own directory tree under public/:
;;   public/<source-name>/index.html
;;   public/<source-name>/data.html
;;   public/<source-name>/docs.html
;;   public/<source-name>/reports/all.json
;;   public/<source-name>/reports/all.xml
;;   public/<source-name>/reports/all.org
;;   public/<source-name>/reports/bugs.json  (etc.)
;;   public/<source-name>/reports/stats.json
;;   public/<source-name>/events/<mid-hash>/<file>.ics
;;   public/<source-name>/events/announcements.ics
;;   public/<source-name>/events/announcements-open.ics
;;   public/<source-name>/events/announcements-closed.ics
;;   public/<source-name>/reports/events.json
;;   public/<source-name>/reports/events.org
;;   public/<source-name>/reports/events-closed.json
;;   public/<source-name>/reports/events-closed.org
;;   public/<source-name>/text/<mid-hash>/<file>
;;   public/<source-name>/patches/<mid-hash>/<file>
;;
;; Usage:
;;   bb export               -- export everything (skip if nothing changed)
;;   bb export all           -- the same, spelled out
;;   bb export root          -- regenerate public/index.html (source listing)
;;   bb export --index-only  -- same as "root"
;;   bb export --force       -- export even if nothing changed
;;   bb export -n src        -- export only source "src"
;;   bb export -p 2          -- only priority >= 2
;;   bb export -s 3          -- only status >= 3
;;   bb export --closed-retention 90d  -- drop reports closed before a date/duration
;;   bb export --topics-filter a,b     -- only reports with one of these topics
;;   bb export --html-theme <name|path|url> --html-page-size <n>
;;             --html-columns <cols> --html-columns-sort <col>
;;                           -- forwarded to the index/stats/docs sub-scripts
;;
;; Environment / defaults:
;;   BONE_DB -- path to db (default: ./data/bone-db)

(ns bone-export
  (:require [babashka.process :as process]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.java.io :as io]
            [taoensso.timbre :as log]
            [bone.common :refer [parse-headers get-header slugify mid-hash
                                 format-date-iso report-priority parse-delay
                                 bone-schema report-type-spec
                                 text-attachment? email-body-text]]
            [bone.config :refer [load-config db-path build-source-map]]
            [bone.periods :as periods]
            [bone.export :refer [bone-format format-date parse-cutoff-date
                                 extract-bracketed-id-raw
                                 report-status report-descendant-count
                                 reproducible-config-str type->plural
                                 votes-by-report vote-counts
                                 load-mailmap parse-cli-args]]
            [bone.ics :refer [ics-file? normalize-ics-eol
                              extract-vevents extract-vtimezones
                              dedupe-vevents dedupe-vtimezones build-vcalendar]]
            [bone.common-bb :refer [load-datalevin-pod! all-reports dq dpull
                                    fetch-attachment-data
                                    get-last-modified]]
            [bone.html-bb :refer [set-theme! head-hiccup footer-css theme-toggle-css bone-footer
                                  wrap-js spit-html theme-toggle-js nav-bar
                                  feed-url]]
            [hiccup2.core :as h]))

(load-datalevin-pod!)

;; ---------------------------------------------------------------------------
;; File-based export timestamp
;; The export is fully read-only w.r.t. the database.
;; ---------------------------------------------------------------------------

(def ^:private last-export-file "data/.last-export")

(defn- get-last-export
  "Read the last export timestamp from data/.last-export, or nil.
  A corrupt file means the next run cannot be skipped -- log so the
  operator knows why."
  []
  (let [f (io/file last-export-file)]
    (when (.exists f)
      (try (java.util.Date. ^long (parse-long (str/trim (slurp f))))
           (catch Exception e
             (log/warn "Could not parse" last-export-file "-- exporting."
                       (.getMessage e))
             nil)))))

(defn- clear-last-export!
  "Delete data/.last-export so the next run is not skipped."
  []
  (let [f (io/file last-export-file)]
    (when (.exists f) (.delete f))))

(defn- save-last-export!
  "Write the export timestamp to data/.last-export."
  [^java.util.Date ts]
  (io/make-parents last-export-file)
  (spit last-export-file (str (.getTime ts))))

;; ---------------------------------------------------------------------------
;; Atomic export via staging directory
;; ---------------------------------------------------------------------------

(defn- delete-dir!
  "Recursively delete a directory and its contents."
  [^java.io.File dir]
  (when (.exists dir)
    (doseq [f (reverse (file-seq dir))]
      (.delete ^java.io.File f))))

(defn- move-dir!
  "Move `src` to `dst` using Files/move. Tries ATOMIC_MOVE first,
  falls back to a plain move if the filesystem does not support it."
  [^java.io.File src ^java.io.File dst]
  (try
    (java.nio.file.Files/move (.toPath src) (.toPath dst)
                              (into-array java.nio.file.CopyOption
                                          [java.nio.file.StandardCopyOption/ATOMIC_MOVE]))
    (catch Exception _
      (java.nio.file.Files/move (.toPath src) (.toPath dst)
                                (into-array java.nio.file.CopyOption
                                            [java.nio.file.StandardCopyOption/REPLACE_EXISTING])))))

(defn- same-content?
  "True when both files hold the same bytes."
  [^java.io.File a ^java.io.File b]
  (and (= (.length a) (.length b))
       (java.util.Arrays/equals (java.nio.file.Files/readAllBytes (.toPath a))
                                (java.nio.file.Files/readAllBytes (.toPath b)))))

(defn- keep-unchanged-mtimes!
  "Give every file of `staging-dir` that is byte-identical to the one
  `target-dir` already publishes the mtime of that file: the web
  server derives ETag/Last-Modified from it, so clients do not
  download again what did not change.  Every export writes every
  file; this is the only thing relating a run to the previous one.
  Returns the relative paths that are new, changed or gone."
  [staging-dir target-dir]
  (let [rel-files (fn [dir]
                    (let [root (.toPath (io/file dir))]
                      (into #{}
                            (comp (filter #(.isFile ^java.io.File %))
                                  (map #(str (.relativize root (.toPath ^java.io.File %)))))
                            (file-seq (io/file dir)))))
        staged    (rel-files staging-dir)
        published (rel-files target-dir)
        same      (into #{}
                        (filter #(same-content? (io/file staging-dir %)
                                                (io/file target-dir %)))
                        (filter published staged))]
    (doseq [path same]
      (.setLastModified (io/file staging-dir path)
                        (.lastModified (io/file target-dir path))))
    (into (sorted-set)
          (remove same)
          (into staged published))))

(defn- clean-stale-old-dirs!
  "Remove any leftover `<target>.old-*` directories from a previous
  crashed swap so they don't accumulate."
  [^java.io.File target]
  (let [parent (.getParentFile target)
        prefix (str (.getName target) ".old-")]
    (when (.isDirectory parent)
      (doseq [^java.io.File f (.listFiles parent)
              :when           (and (.isDirectory f)
                         (str/starts-with? (.getName f) prefix))]
        (delete-dir! f)))))

(defn- atomic-swap-dir!
  "Replace `target-dir` with `staging-dir`.
  Moves the old target to a temp name, moves staging into place,
  then deletes the old directory.  On failure of the second move,
  restores the previous target so callers never see a missing dir."
  [staging-dir target-dir]
  (let [target      (io/file target-dir)
        staging     (io/file staging-dir)
        old         (io/file (str target-dir ".old-" (System/currentTimeMillis)))
        had-target? (.exists target)]
    (clean-stale-old-dirs! target)
    (when had-target?
      (move-dir! target old))
    (try
      (move-dir! staging target)
      (when had-target?
        (delete-dir! old))
      (catch Exception e
        (when (and had-target? (.exists old) (not (.exists target)))
          (try (move-dir! old target)
               (catch Exception _
                 (log/error "Could not restore previous target from"
                            (.getAbsolutePath old)))))
        (throw e)))))

;; ---------------------------------------------------------------------------
;; --closed-retention: resolve a date or duration to a cutoff java.util.Date.
;; Reports closed before that date are excluded from export.
;; ---------------------------------------------------------------------------

(defn- drop-old-closed
  "Remove reports closed before `cutoff-date`."
  [reports ^java.util.Date cutoff-date]
  (remove (fn [r]
            (when-let [closed-email (:report/closed r)]
              (when-let [^java.util.Date closed-at (:email/date-sent closed-email)]
                (.before closed-at cutoff-date))))
          reports))

(defn- resolve-closed-retention [v]
  (when v
    (try
      (or (parse-cutoff-date v)
          (do
            (log/error "Invalid --closed-retention:" v
                       "(expected ISO date or duration like 90d, 6m, 1y)")
            (System/exit 1)))
      (catch Exception e
        (log/error "Invalid --closed-retention:" v "--" (.getMessage e))
        (System/exit 1)))))

(defn- resolve-topics-filter
  "Parse the CLI topics filter into a set of lower-cased topic strings.
  Accepts a comma-separated string.  Returns nil when no filter is active."
  [v]
  (when v
    (let [topics (->> (str/split v #",")
                      (map str/trim)
                      (remove str/blank?))]
      (when (seq topics)
        (set (map str/lower-case topics))))))

(defn- filter-by-topics
  "Keep only reports one of whose space-separated :report/topic-value
  tokens matches one of the given topics (case-insensitive).  Returns
  all reports when `topics` is nil."
  [reports topics]
  (if topics
    (filter (fn [r]
              (when-let [t (:report/topic-value r)]
                (some topics (str/split (str/lower-case t) #"\s+"))))
            reports)
    reports))

;; ---------------------------------------------------------------------------
;; DB queries
;; ---------------------------------------------------------------------------

(defn all-reports-by-date [db]
  (let [epoch (java.util.Date. 0)]
    (sort-by #(or (get-in % [:report/email :email/date-sent]) epoch)
             #(compare %2 %1)
             (all-reports db))))

;; ---------------------------------------------------------------------------
;; Formatting helpers
;; ---------------------------------------------------------------------------

(defn- attachment-basename
  "Return the basename of an attachment filename (handles absolute paths).
  Hostile or degenerate filenames (nil, \"\", \".\", \"..\") fall back to
  a stable name derived from a hash of the raw filename, so a crafted
  attachment can neither crash the export nor escape its directory."
  [att]
  (let [filename (:attachment/filename att)
        base     (some-> filename io/file .getName)]
    (if (or (nil? base) (#{"" "." ".."} base))
      (str "attachment-" (mid-hash (str filename)) ".txt")
      base)))

(defn- text-attachment-basename
  "Basename suffixed with .txt unless it ends in .txt or .log: a
  text/plain part named x.html must not be served as a page."
  [att]
  (let [base (attachment-basename att)]
    (if (re-find #"(?i)\.(?:txt|log)$" base)
      base
      (str base ".txt"))))

(defn- published-text-attachments
  "[att name] pairs for the publishable text attachments among `atts`,
  names made distinct (x and x.txt both give x.txt: the second becomes
  x-2.txt).  Shared by the JSON listing and dump-text!, so they agree."
  [atts]
  (first
   (reduce (fn [[pairs seen] att]
             (let [base (text-attachment-basename att)
                   pick (fn [n]
                          (if (= n 1)
                            base
                            (str/replace base #"(?i)(\.(?:txt|log))$" (str "-" n "$1"))))
                   name (some #(let [c (pick %)]
                                 (when-not (seen (str/lower-case c)) c))
                              (iterate inc 1))]
               [(conj pairs [att name]) (conj seen (str/lower-case name))]))
           [[] #{}]
           (filter #(and (text-attachment? %) (:attachment/data %)) atts))))

(defn- close-flag [report]
  (if (:report/closed report)
    (case (:report/close-reason report)
      :canceled   "C"
      :expired    "E"
      :superseded "S"
      "R")
    "-"))

(defn- flags-str [report]
  (str (if (:report/acked report) "A" "-")
       (if (:report/owned report) "O" "-")
       (close-flag report)))

(defn- build-maintainers
  "Current maintainers per source, from the config.
   Returns source-name -> #{maintainer-emails}."
  [source-map]
  (update-vals source-map (comp set periods/current-maintainers)))

(defn- build-author-names
  "Build a {lowercased-addr -> latest-known author-name} map by scanning
  all emails.  Used to display role-bearing addresses (owner, etc.) by
  display name in exports rather than as bare email local-parts."
  [db]
  (let [pairs  (dq '[:find ?addr ?name ?date
                     :where
                     [?e :email/author-address ?addr]
                     [?e :email/author-name ?name]
                     [?e :email/date-sent ?date]]
                   db)
        latest (reduce (fn [m [addr name date]]
                         (let [k    (str/lower-case addr)
                               prev (get m k)]
                           (if (or (nil? prev)
                                   (.after ^java.util.Date date ^java.util.Date (second prev)))
                             (assoc m k [name date])
                             m)))
                       {} pairs)]
    (update-vals latest first)))

;; ---------------------------------------------------------------------------
;; Report -> map
;; ---------------------------------------------------------------------------

;; Defined with the export context below; declared here because the
;; report->map helpers above the context block already use it.
(declare get-header-cached)

(defn- archived-at
  "Archived-At header value; the first one when the header is repeated
  (get-header then returns a vector)."
  [email]
  (let [v (get-header-cached (:email/headers-edn email) "Archived-At")]
    (if (vector? v) (first v) v)))

(defn- raw-message-id
  "Original-case Message-Id from stored headers; nil for synthetic emails.
  Exports use this because public-inbox compares mids case-sensitively."
  [email]
  (extract-bracketed-id-raw
   (get-header-cached (:email/headers-edn email) "Message-Id")))

(defn- export-mid
  "Message-Id to expose in exports: original case when available, else
  the normalized DB key."
  [report email]
  (or (raw-message-id email) (:report/message-id report)))

(defn- sender-role
  "Determine role of sender for a given source context."
  [from source-name maintainers-map]
  (when (and (seq from) source-name)
    (let [from-lc (str/lower-case from)]
      (when (contains? (get maintainers-map source-name #{}) from-lc)
        "maintainer"))))

(def ^:private address-fields
  "Report address attrs to extract into the output map."
  [[:report/acked-address     :acked]
   [:report/owned-address     :owned]
   [:report/closed-address    :closed]
   [:report/urgent-address    :urgent]
   [:report/important-address :important]])

(def ^:private proxy-address-pairs
  "Triplets [ref-attr address-key proxy-key] for extracting the maintainer
  author-address.  The proxy key is only emitted when it differs from the
  corresponding address key (i.e. a `-by` directive pointed the attribute
  at someone other than the pose email's sender)."
  [[:report/acked     :acked     :acked-proxy]
   [:report/owned     :owned     :owned-proxy]
   [:report/closed    :closed    :closed-proxy]
   [:report/urgent    :urgent    :urgent-proxy]
   [:report/important :important :important-proxy]])

(defn- assoc-state-name
  "Attach `name-k` when the display name of the address under `addr-k`
  is known (looked up via the global author-names map built once per
  export)."
  [m addr-k name-k author-names]
  (if-let [addr (get m addr-k)]
    (if-let [nm (get author-names (str/lower-case addr))]
      (assoc m name-k nm)
      m)
    m))

(defn- assoc-state-names
  "Attach :owned-name and :acked-name when known."
  [m author-names]
  (-> m
      (assoc-state-name :owned :owned-name author-names)
      (assoc-state-name :acked :acked-name author-names)))

(defn- assoc-from-addresses
  "Extract addresses from report: direct string attrs and author-address of ref attrs.
  Omits -proxy keys when their value equals the corresponding address key."
  [m report]
  (as-> m m
    (reduce (fn [m [rk mk]]
              (if-let [v (get report rk)]
                (assoc m mk v)
                m))
            m address-fields)
    (reduce (fn [m [rk mk proxy-mk]]
              (if-let [v (get report rk)]
                (let [addr (:email/author-address v)]
                  (if (= addr (get m mk))
                    m
                    (assoc m proxy-mk addr)))
                m))
            m proxy-address-pairs)))

(defn- strip-angle-brackets [s]
  (when s (str/replace s #"^<|>$" "")))

(defn- archive-url
  "Compute the archive URL for a report, or nil."
  [report email source-map]
  (let [source-name (:email/source email)
        src-type    (get-in source-map [source-name :source-type])]
    (when-not (#{:alias :mailbox} src-type)
      (let [;; Archived-At is sender-controlled and published as <a href>
            ;; and RSS <link>: http(s) only (no javascript:/data:).
            raw (when-let [aa (archived-at email)]
                  (when (re-matches #"(?i)https?://\S+" aa) aa))
            mid (strip-angle-brackets (export-mid report email))
            fmt (get-in source-map [source-name :archive-format-string])]
        (if (and fmt mid) (str/replace fmt "%s" mid) raw)))))

(defn- report-vote-fields
  "Build vote-related fields from vote data."
  [report-votes]
  (when (seq report-votes)
    (let [{:keys [up down null]} (vote-counts report-votes)
          total                  (+ up down null)]
      (cond-> {}
        (pos? total) (assoc :votes (str (- up down) "/" total))
        (pos? up)    (assoc :votes-up up)
        (pos? down)  (assoc :votes-down down)
        (pos? null)  (assoc :votes-null null)))))

(defn- report-series-fields [series]
  (when series
    (let [patches (:series/patches series)]
      {:id       (:series/id series)
       :received (count patches)
       :expected (:series/expected series)
       :complete (= (count patches) (:series/expected series))
       :closed   (some? (:series/closed series))})))

(defn- patch-basename
  "Return the basename of a :report/patches entry (handles absolute paths)."
  [p]
  (.getName (io/file (:patch/filename p))))

(defn- report-patch-fields [report]
  (when (seq (:report/patches report))
    (let [h (mid-hash (:report/message-id report))]
      (mapv (fn [p]
              (cond-> {:file   (str h "/" (patch-basename p))
                       :source (name (:patch/source p))}
                (:patch/author p)  (assoc :author  (:patch/author p))
                (:patch/subject p) (assoc :subject (:patch/subject p))
                (:patch/date p)    (assoc :date    (:patch/date p))))
            (:report/patches report)))))

(def ^:private inline-ics-basename "inline.ics")

(defn- event-ics-files
  "The ICS files to publish for one announcement, as
  [{:basename ... :content ...}].  .ics attachments are published as-is
  (only CRLF-normalized); when an announcement carries no .ics attachment but has
  inline VEVENT content, a single synthetic inline.ics is built from the
  body (VEVENTs deduped by UID, referenced VTIMEZONEs carried along).
  Shared by dump-events! (writes) and report-attachment-files (lists) so
  the files on disk and the :events JSON entries never diverge."
  [report att-email]
  (let [ics-atts (filter #(and (ics-file? (:attachment/filename %))
                               (:attachment/data %))
                         (:email/attachments att-email))]
    (if (seq ics-atts)
      ;; Attachments are published essentially as-is; only line endings are
      ;; normalized to CRLF (RFC 5545 requires it) so per-report files and
      ;; the combined calendars agree on EOLs.
      (mapv (fn [att] {:basename (attachment-basename att)
                       :content  (normalize-ics-eol (:attachment/data att))})
            ics-atts)
      (let [body    (email-body-text att-email)
            vevents (dedupe-vevents (extract-vevents body))]
        (when (seq vevents)
          (let [cal-name (or (get-in report [:report/email :email/subject]) "event")]
            [{:basename inline-ics-basename
              :content  (build-vcalendar cal-name vevents
                                         (dedupe-vtimezones (extract-vtimezones body)))}]))))))

(defn- report-attachment-files
  "Build :events and :texts fields from lazy-fetched attachment data."
  [report att-email]
  (let [h     (mid-hash (:report/message-id report))
        texts (when (:report/has-text-attachments report)
                (mapv (fn [[_ nm]] {:file (str h "/" nm)})
                      (published-text-attachments (:email/attachments @att-email))))]
    (cond-> {}
      (and (= :announcement (:report/type report))
           (:report/has-ics report))
      (assoc :events
             (mapv (fn [f] {:file (str h "/" (:basename f))})
                   (event-ics-files report @att-email)))
      (seq texts)
      (assoc :texts texts))))

;; ---------------------------------------------------------------------------
;; Export context -- bound for the duration of one export run.
;; Used by map-reports, dump-events!, dump-text!, and dump-events-ics!
;; to access the DB and votes without threading parameters through
;; every dump-* function.
;; ---------------------------------------------------------------------------

(def ^:dynamic ^:private *export-ctx*
  "Export context: {:db <datalevin-db> :votes {eid -> [vote-maps]}
  :config <config> :author-names {lc-addr -> display-name}
  :report-cache (atom {eid -> exported-map})
  :headers-cache (atom {headers-edn-string -> parsed-pairs})}"
  {:db nil :votes {} :config nil :author-names {}
   :report-cache (atom {}) :headers-cache (atom {})})

(defn- build-export-ctx [db votes config]
  {:db           db
   :votes        votes
   :config       config
   :author-names (merge (build-author-names db) (load-mailmap))
   ;; report->map is pure given the (stable) context, yet every output
   ;; file re-maps its slice -- a closed patch is mapped for all.json,
   ;; all.org, patches.json, patches.org, all-closed.*, patches-closed.*
   ;; etc.  Cache by eid so each report is mapped exactly once per run.
   :report-cache  (atom {})
   ;; headers-edn is a ~5KB EDN string per email; parsing it dominates
   ;; the mapping pass (archived-at + raw-message-id, plus relation
   ;; references to the same email).  Cache the parse by string content.
   :headers-cache (atom {})})

(defn- ctx-db [] (:db *export-ctx*))
(defn- ctx-votes [] (:votes *export-ctx*))
(defn- ctx-config [] (:config *export-ctx*))
(defn- ctx-author-names [] (:author-names *export-ctx*))
(defn- ctx-report-cache [] (:report-cache *export-ctx*))
(defn- ctx-headers-cache [] (:headers-cache *export-ctx*))

(defn- get-header-cached
  "Like `common/get-header`, but parses each headers-edn string at most
  once per export run.  Header parsing (edn/read-string of a ~5KB
  string) otherwise dominates the report->map pass at scale."
  [headers-edn header-name]
  (when headers-edn
    (let [cache (ctx-headers-cache)]
      (get-header (or (get @cache headers-edn)
                      (let [p (parse-headers headers-edn)]
                        (swap! cache assoc headers-edn p)
                        p))
                  header-name))))

(def ^:private default-awaiting-delay-days 14)

(defn- awaiting-reply?
  "True when a report is open, last activity was by a maintainer,
  the OP is not a maintainer, and the configured delay has elapsed.
  When the OP is themselves a maintainer, \"awaiting reply\" makes no
  semantic sense -- we are not waiting for a maintainer to answer their
  own thread."
  [report source-name source-map maintainers-map]
  (when (and (not (:report/closed report))
             (:report/last-activity report)
             (:report/last-activity-address report))
    (let [last-addr (str/lower-case (:report/last-activity-address report))
          op-addr   (some-> (get-in report [:report/email :email/author-address])
                            str/lower-case)
          last-role (sender-role last-addr source-name maintainers-map)
          op-role   (when op-addr
                      (sender-role op-addr source-name maintainers-map))]
      (when (and last-role (not op-role))
        (let [config                   (ctx-config)
              src-cfg                  (get source-map source-name)
              delay-str                (or (:awaiting-delay src-cfg)
                             (:awaiting-delay config))
              ;; Guard both failure modes of parse-delay: nil on a
              ;; valueless string, throw on unknown units.
              delay-days               (or (when delay-str
                                             (try (parse-delay delay-str)
                                                  (catch Exception _ nil)))
                                           default-awaiting-delay-days)
              ^java.util.Date last-act (:report/last-activity report)
              elapsed-ms               (- (System/currentTimeMillis) (.getTime last-act))
              elapsed-days             (/ elapsed-ms (* 24 60 60 1000))]
          (>= elapsed-days delay-days))))))

(def ^:private export-rel-key
  "Public names for relation kinds.  The supersedes pair is stored from
  the closed report's side (closure-relation-rows: :rel/from = the
  report being closed, :rel/kind :supersedes), so read literally the
  closed report would export \"supersedes\" and its replacement
  \"superseded-by\" -- backwards for any reader.  Flip the pair at the
  export boundary; :resolves and :duplicates already read correctly."
  {:supersedes    :superseded-by
   :superseded-by :supersedes})

(defn- group-relations
  "Build the per-kind relation summary for a pulled report.
  Outgoing relations (:rel/_from) cover all kinds; incoming :related-to
  (:rel/_to) is added because the symmetric kind canonicalises to the
  smaller-eid side, so the other report only sees it via incoming."
  [report source-map]
  (let [self-eid        (:db/id report)
        ;; Go through archive-url so linked reports get the same
        ;; treatment as the report itself: https-only validation of the
        ;; sender-controlled Archived-At header and :archive-format-string
        ;; substitution, keyed on the linked report's own source.
        archive         (fn [other-r]
                          (archive-url other-r (:report/email other-r) source-map))
        format-rel      (fn [from-side? rel]
                          (let [other (if from-side? (:rel/to rel) (:rel/from rel))
                                a     (archive other)
                                subj  (get-in other [:report/email :email/subject])
                                mid   (export-mid other (:report/email other))]
                       (cond-> {:message-id mid}
                         (:report/type other) (assoc :type (name (:report/type other)))
                         subj                 (assoc :subject subj)
                         a                    (assoc :archived-at a)
                         (:rel/setter rel)    (assoc :setter (:rel/setter rel))
                         (:rel/posed-at rel)  (assoc :posed-at (format-date-iso (:rel/posed-at rel)))
                         (:rel/value rel)     (assoc :value (:rel/value rel)))))
        active-not-self (fn [other-key]
                          (filter #(and (:rel/active? %)
                                        (not= self-eid (:db/id (other-key %))))))
        out             (sequence (comp (active-not-self :rel/to)
                                   (map (juxt :rel/kind #(format-rel true %))))
                             (:rel/_from report))
        in-related      (sequence (comp (active-not-self :rel/from)
                                   (filter #(= :related-to (:rel/kind %)))
                                   (map (juxt :rel/kind #(format-rel false %))))
                             (:rel/_to report))]
    (reduce-kv (fn [m k entries]
                 (let [k' (keyword (name k))]
                   (assoc m (export-rel-key k' k') (mapv second entries))))
               {}
               (group-by first (concat out in-related)))))

(defn report->map [report source-map maintainers-map report-votes]
  (let [email       (:report/email report)
        source-name (:email/source email)
        db          (ctx-db)
        att-data    (delay (fetch-attachment-data db (:report/message-id report)))
        att-email   (delay (:report/email @att-data))
        from        (or (:email/author-address email) "")
        from-name   (or (get (ctx-author-names) (str/lower-case from))
                        (:email/author-name email))
        arch        (archive-url report email source-map)
        relations   (group-relations report source-map)
        role        (sender-role from source-name maintainers-map)
        awaiting?   (awaiting-reply? report source-name source-map maintainers-map)]
    (-> {:type     (name (:report/type report))
         :subject  (or (:email/subject email) "")
         :from     from
         :date     (format-date (:email/date-sent email))
         ;; Keep the Date object itself for internal formatters (RSS, Org).
         ;; Cheshire serializes java.util.Date to ISO-8601 in JSON output.
         :date-raw (:email/date-sent email)
         :flags    (flags-str report)
         :status   (report-status report)
         :priority (report-priority report)
         :replies  (report-descendant-count report)}
        (assoc-from-addresses report)
        (assoc-state-names (ctx-author-names))
        (cond->
            from-name                       (assoc :from-name from-name)
            role                            (assoc :role role)
            (:report/message-id report)     (assoc :message-id (export-mid report email))
            (:report/version report)        (assoc :version (:report/version report))
            (:report/topic-value report)    (assoc :topic (:report/topic-value report))
            (:report/patch-seq report)      (assoc :patch-seq (:report/patch-seq report))
            (:report/patch-source report)   (assoc :patch-source (mapv name (sort (:report/patch-source report))))
            ;; Sorted for reproducible exports (cardinality-many = set).
            (seq (:report/trailers report)) (assoc :trailers (vec (sort (:report/trailers report))))
            arch                            (assoc :archived-at arch)
            (:report/deadline-value report) (assoc :deadline (format-date-iso (:report/deadline-value report)))
            (:report/last-activity report)  (assoc :last-activity (format-date-iso (:report/last-activity report)))
            awaiting?                       (assoc :awaiting true)
            (:report/expiry-value report)   (assoc :expiry (format-date-iso (:report/expiry-value report)))
            (:report/close-reason report)   (assoc :close-reason (name (:report/close-reason report)))
            (and (= :expired (:report/close-reason report))
                 (:email/date-sent (:report/closed report)))
            (assoc :expired-date (format-date-iso (:email/date-sent (:report/closed report)))))
        (merge (report-vote-fields report-votes))
        (cond->
            (:report/series report) (assoc :series (report-series-fields (:report/series report))))
        ;; Qualified relations exported as one field per kind.
        (merge relations)
        (cond->
            (seq (:report/patches report)) (assoc :patches (report-patch-fields report)))
        (merge (report-attachment-files report att-email))
        ;; Ensure closed is truthy when close-reason is set (auto-superseded
        ;; reports may lack :report/closed-address, leaving :closed unset).
        (as-> m (if (and (:close-reason m) (not (:closed m)))
                  (assoc m :closed "auto")
                  m)))))

(defn- map-reports
  "Map reports through report->map, looking up votes from export context.
  Memoized by report eid for the duration of the export run, so the
  many output files that cover overlapping report slices each pay the
  mapping cost only once."
  [reports source-map maintainers-map]
  (let [av    (ctx-votes)
        cache (ctx-report-cache)]
    (mapv (fn [r]
            (let [eid (:db/id r)]
              (or (get @cache eid)
                  (let [m (report->map r source-map maintainers-map (get av eid))]
                    (swap! cache assoc eid m)
                    m))))
          reports)))

;; ---------------------------------------------------------------------------
;; Source metadata for JSON envelope
;; ---------------------------------------------------------------------------

(defn- source-metadata
  "Build metadata map for a single source."
  [source-name source-map]
  (let [cfg (get source-map source-name)]
    (cond-> {:source-type (or (:source-type cfg) :mailbox)}
      (:list cfg)         (assoc :list          (:list cfg))
      (:alias cfg)        (assoc :alias         (:alias cfg))
      (:to cfg)           (assoc :to            (:to cfg))
      (:list-archive cfg) (assoc :list-archive  (:list-archive cfg))
      (:archive-format-string cfg) (assoc :archive-format-string (:archive-format-string cfg))
      (:base-url cfg)     (assoc :base-url      (:base-url cfg))
      (:website cfg)        (assoc :website        (:website cfg))
      (:contribute-url cfg) (assoc :contribute-url (:contribute-url cfg)))))

;; ---------------------------------------------------------------------------
;; XML helpers
;; ---------------------------------------------------------------------------

(defn- xml-escape [s]
  (when s
    (-> s
        (str/replace "&" "&amp;")
        (str/replace "<" "&lt;")
        (str/replace ">" "&gt;")
        (str/replace "\"" "&quot;")
        (str/replace "'" "&apos;"))))

;; ---------------------------------------------------------------------------
;; Filtering
;; ---------------------------------------------------------------------------

(defn- filter-reports
  "Filter reports by optional criteria: source name, type, min priority/status."
  [reports {:keys [source type min-priority min-status]}]
  (cond->> reports
    source       (filter #(= source (get-in % [:report/email :email/source])))
    type         (filter #(= type (:report/type %)))
    min-priority (filter #(>= (report-priority %) min-priority))
    min-status   (filter #(>= (report-status %) min-status))))

(defn- open-reports
  "Keep only reports that are not closed."
  [reports]
  (remove :report/closed reports))

;; ---------------------------------------------------------------------------
;; Per-type helpers
;; ---------------------------------------------------------------------------

(def report-types
  "Ordered keywords of every report type, driven by `common/report-type-spec`."
  (mapv :type report-type-spec))

(def rss-limit 50)

;; ---------------------------------------------------------------------------
;; Per-source export functions
;; ---------------------------------------------------------------------------

(defn dump-json!
  "Dump reports as JSON for a single source."
  ([reports out-dir source-name source-map maintainers-map]
   (dump-json! reports out-dir source-name source-map maintainers-map "all.json" nil))
  ([reports out-dir source-name source-map maintainers-map basename extra-meta]
   (let [data     (map-reports reports source-map maintainers-map)
         envelope (merge {:bone-format bone-format
                          :source      source-name
                          :reports     data}
                         (source-metadata source-name source-map)
                         extra-meta)
         filename (str out-dir "/" basename)]
     (spit filename (json/generate-string envelope {:pretty true}))
     (when (seq data)
       (log/info "Wrote" (count data) "reports to" filename)))))

(def ^:private rfc822-formatter
  ;; DateTimeFormatter is immutable and thread-safe.  Pattern matches
  ;; SimpleDateFormat's "EEE, dd MMM yyyy HH:mm:ss Z" output (e.g.
  ;; "Mon, 12 May 2026 14:30:45 +0000") -- do not substitute with
  ;; RFC_1123_DATE_TIME, which emits "GMT" and a non-padded day.
  (-> (java.time.format.DateTimeFormatter/ofPattern "EEE, dd MMM yyyy HH:mm:ss Z")
      (.withLocale java.util.Locale/ENGLISH)
      (.withZone java.time.ZoneOffset/UTC)))

(defn- rfc822-date
  "Format a java.util.Date as an RFC 822 date string (for RSS)."
  [^java.util.Date d]
  (when d
    (.format rfc822-formatter (.toInstant d))))

(defn- rss-author [m]
  (let [email (:from m)
        name  (:from-name m)]
    (xml-escape (if (and name (not= name email))
                  (str email " (" name ")")
                  email))))

(defn- rss-guid [m]
  (let [arch (:archived-at m)
        mid  (:message-id m)]
    (cond
      (seq arch) {:value (xml-escape arch) :permalink true}
      mid        {:value (xml-escape (str "urn:message-id:" mid)) :permalink false})))

(defn- report->rss-item [m]
  (let [title   (xml-escape (:subject m))
        link    (or (:archived-at m) "")
        date    (rfc822-date (:date-raw m))
        author  (rss-author m)
        guid    (rss-guid m)
        flags   (:flags m)
        replies (:replies m)
        desc    (xml-escape
                 (str "[" (:type m) "] flags:" flags " replies:" replies
                      (when-let [r (:role m)]     (str " role:" r))
                      (when-let [v (:version m)]  (str " version:" v))
                      (when-let [t (:topic m)]    (str " topic:" t))
                      (when-let [d (:deadline m)] (str " deadline:" d))
                      (when-let [d (:expiry m)]   (str " expiry:" d))
                      (when-let [s (:series-summary m)] (str " series:" s))))]
    (str "    <item>\n"
         "      <title>" title "</title>\n"
         (when (seq link)
           (str "      <link>" (xml-escape link) "</link>\n"))
         (when guid
           (if (:permalink guid)
             (str "      <guid>" (:value guid) "</guid>\n")
             (str "      <guid isPermaLink=\"false\">" (:value guid) "</guid>\n")))
         (when date
           (str "      <pubDate>" date "</pubDate>\n"))
         (when-let [role (:role m)]
           (str "      <category>" (xml-escape role) "</category>\n"))
         "      <author>" author "</author>\n"
         "      <description>" desc "</description>\n"
         "    </item>")))

(defn- cover-seq?
  "True for a cover letter's patch-seq: \"0/5\", or \"00/12\" as git
  format-patch pads it from ten patches on."
  [patch-seq]
  (boolean (some->> patch-seq (re-find #"^0+/"))))

(defn- series-status-summary
  "Build a short status summary for a folded series, e.g. \"3/5 acked, 1 open\".
  Excludes cover letters (see cover-seq?) from the tally."
  [members]
  (let [patches (remove #(cover-seq? (:patch-seq %)) members)
        counts  (reduce (fn [acc m]
                          (let [flags (:flags m)]
                            (cond
                              (not= \- (nth flags 2)) (update acc :closed (fnil inc 0))
                              (not= \- (nth flags 0)) (update acc :acked (fnil inc 0))
                              :else                   (update acc :open (fnil inc 0)))))
                        {} patches)
        parts   (cond-> []
                  (:acked counts)  (conj (str (:acked counts) " acked"))
                  (:closed counts) (conj (str (:closed counts) " closed"))
                  (:open counts)   (conj (str (:open counts) " open")))]
    (str/join ", " parts)))

(defn- fold-series
  "Fold report maps by series: replace each series group with a single
  representative (cover letter preferred, else first patch by patch-seq).
  Non-series reports pass through unchanged.  Preserves original order
  (the representative appears at the position of the first group member)."
  [report-maps]
  (let [groups (group-by #(get-in % [:series :id]) report-maps)
        seen   (volatile! #{})]
    (reduce (fn [acc m]
              (let [sid (get-in m [:series :id])]
                (if-not sid
                  (conj acc m)
                  (if (contains? @seen sid)
                    acc ;; already emitted representative
                    (let [_       (vswap! seen conj sid)
                          members (get groups sid)
                          sorted  (sort-by #(or (some-> (re-find #"^\d+" (or (:patch-seq %) ""))
                                                        parse-long)
                                                0)
                                           members)
                          cover   (first (filter #(cover-seq? (:patch-seq %)) sorted))
                          rep     (or cover (first sorted))
                          summary (series-status-summary members)]
                      (conj acc (assoc rep :series-summary summary)))))))
            [] report-maps)))

(defn dump-rss!
  "Dump reports as RSS 2.0 for a single source.
  Only includes open reports, capped at rss-limit (50).
  Patch series are folded: one item per series."
  ([reports out-dir source-name source-map maintainers-map]
   (dump-rss! reports out-dir source-name source-map maintainers-map "all.xml" "reports"))
  ([reports out-dir source-name source-map maintainers-map basename feed-label]
   (let [;; 20x headroom: series folding can collapse many reports into
         ;; one item, a plain (take rss-limit) could starve the final cap.
         open     (->> reports open-reports (take (* rss-limit 20)))
         data     (map-reports open source-map maintainers-map)
         data     (->> data fold-series (take rss-limit))
         items    (str/join "\n" (map report->rss-item data))
         ;; RSS 2.0 requires a channel <link>: fall back on the BONE
         ;; pages, then the project website, when no archive is set.
         cfg      (get source-map source-name)
         list-url (or (:list-archive cfg) (:base-url cfg) (:website cfg) "")
         filename (str out-dir "/" basename)]
     ;; No open report: no feed.
     (when (seq data)
       (spit filename
             (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
                  "<rss version=\"2.0\">\n"
                  "  <channel>\n"
                  "    <title>BONE " (xml-escape source-name) " " (xml-escape feed-label) "</title>\n"
                  "    <link>" (xml-escape list-url) "</link>\n"
                  "    <description>Reports from BONE, the Backlog Of Notable Emails</description>\n"
                  items "\n"
                  "  </channel>\n"
                  "</rss>\n"))
       (log/info "Wrote" (count data) "reports to" filename)))))

(defn- format-org-inactive-ts
  "Format a java.util.Date as an Org inactive timestamp like
  [2026-03-12 Thu 20:05]."
  [^java.util.Date d]
  (when d
    (let [out-fmt (doto (java.text.SimpleDateFormat. "yyyy-MM-dd EEE HH:mm"
                                                     java.util.Locale/ENGLISH)
                    (.setTimeZone (java.util.TimeZone/getTimeZone "UTC")))]
      (str "[" (.format out-fmt d) "]"))))

(defn- org-safe
  "Strip characters that would break Org structure: newlines (which
  would split a headline or property) and the :END: token (which
  would close a PROPERTIES drawer prematurely)."
  [s]
  (when s
    (-> (str s)
        (str/replace #"[\r\n]+" " ")
        (str/replace #":END:" ":END :"))))

(def ^:private org-property-rows
  "Ordered :PROPERTIES: entries used by `report->org-entry`.  Each row:
  `[<key in report-map> <:LABEL:> <xf>]`.
  An entry is emitted when `(get m key)` is non-nil; `xf`, when
  non-nil, transforms the value before stringification.  Vector order
  dictates property-drawer order."
  [[:from         "FROM"         org-safe]
   [:date-raw     "DATE"         format-org-inactive-ts]
   [:message-id   "MESSAGE-ID"   #(some-> % strip-angle-brackets org-safe)]
   [:archived-at  "ARCHIVED-AT"  org-safe]
   [:flags        "FLAGS"        nil]
   [:status       "STATUS"       nil]
   [:replies      "REPLIES"      nil]
   [:version      "VERSION"      org-safe]
   [:topic        "TOPIC"        org-safe]
   [:votes        "VOTES"        nil]
   [:votes-up     "VOTES-UP"     nil]
   [:votes-down   "VOTES-DOWN"   nil]
   [:votes-null   "VOTES-NULL"   nil]
   [:acked        "ACKED"        org-safe]
   [:owned        "OWNED"        org-safe]
   [:closed       "CLOSED"       org-safe]
   [:close-reason "CLOSE-REASON" nil]
   [:urgent       "URGENT"       org-safe]
   [:important    "IMPORTANT"    org-safe]
   [:deadline     "DEADLINE"     nil]
   [:expiry       "EXPIRY"       nil]])

(defn- org-property-line
  "Render one :PROPERTIES: entry from a row of `org-property-rows`,
  or `nil` to skip it."
  [m [k label xf]]
  (when-some [raw (get m k)]
    (str ":" label ": " (if xf (xf raw) raw))))

(defn- report->org-entry [m]
  (let [;; Flag position 2 is the close flag: C/E/S/R, or - when open.
        todo    (if (= (nth (:flags m) 2) \-) "TODO" "DONE")
        prio    (case (:priority m)
                  3 "[#A] " 2 "[#B] " 1 "[#C] " "")
        subject (org-safe (:subject m))
        tags    (str ":" (:type m) ":")
        props  (cond-> (keep #(org-property-line m %) org-property-rows)
                  (:series m)
                  (concat [(let [s (:series m)]
                             (str ":SERIES: " (:received s) "/" (:expected s)
                                  (when (:closed s) " closed")))]))]
    (str "* " todo " " prio subject "  " tags "\n"
         (when-let [d (:deadline m)]
           (str "DEADLINE: <" d ">\n"))
         ":PROPERTIES:\n"
         (str/join "\n" props) "\n"
         ":END:\n"
         (let [;; Union of all qualified-relation kinds, deduped by mid.
               all-related (->> [:resolves :resolved-by
                                 :supersedes :superseded-by
                                 :duplicates :duplicated-by
                                 :related-to]
                                (mapcat #(get m %))
                                (filter :message-id)
                                (group-by :message-id)
                                vals
                                (map first))]
           (when (seq all-related)
             (str "\nRelated:\n"
                  (str/join "\n"
                            (map (fn [r]
                                   (str "- [" (:type r) "] " (:message-id r)
                                        (when-let [a (:archived-at r)]
                                          (str " (" a ")"))))
                                 all-related))
                  "\n"))))))

(defn dump-org!
  "Dump reports as Org for a single source."
  ([reports out-dir source-name source-map maintainers-map]
   (dump-org! reports out-dir source-name source-map maintainers-map "all.org" "reports"))
  ([reports out-dir source-name source-map maintainers-map basename title-label]
   (let [data     (map-reports reports source-map maintainers-map)
         filename (str out-dir "/" basename)]
     (when (seq data)
       (let [entries (str/join "\n" (map report->org-entry data))]
         (spit filename
               (str "#+TITLE: BONE " source-name " " title-label "\n"
                    "#+DATE: " (java.time.LocalDate/now) "\n\n"
                    entries))
         (log/info "Wrote" (count data) "reports to" filename))))))

(defn dump-votes!
  "Export votes.json for a single source.
  Format: {\"<mid>\": {\"+1\": [{voter, message-id}], \"-1\": [...], \"0\": [...]}}"
  [reports out-dir]
  (let [av      (ctx-votes)
        entries (reduce
                  (fn [acc report]
                    (let [mid   (export-mid report (:report/email report))
                          votes (get av (:db/id report))]
                      (if (seq votes)
                        (let [grouped (group-by :value votes)
                              fmt     (fn [vs]
                                        (mapv (fn [{:keys [voter email-mid-raw email-mid]}]
                                                {:voter voter
                                                 :message-id (or email-mid-raw email-mid)})
                                              vs))]
                          (assoc acc mid {"+1" (fmt (:up grouped))
                                          "-1" (fmt (:down grouped))
                                          "0"  (fmt (:null grouped))}))
                        acc)))
                  {}
                  reports)]
    (when (seq entries)
      (let [filename (str out-dir "/votes.json")]
        (spit filename (json/generate-string entries {:pretty true}))
        (log/info "Wrote" (count entries) "report(s) with votes to" filename)))))

(defn dump-patches!
  "Export patch files for a single source.
  Patch text is not in the default pull pattern, so it is fetched on
  demand here -- only for the reports actually written."
  [reports patches-dir]
  (let [db    (ctx-db)
        reps  (filter #(seq (:report/patches %)) reports)
        total (reduce (fn [n report]
                        (let [h       (mid-hash (:report/message-id report))
                              dir     (io/file patches-dir h)
                              patches (:report/patches
                                       (dpull db '[{:report/patches [:patch/filename :patch/text]}]
                                              (:db/id report)))]
                          (.mkdirs dir)
                          (doseq [p patches]
                            (spit (io/file dir (patch-basename p)) (:patch/text p)))
                          (+ n (count patches))))
                      0
                      reps)]
    (when (pos? total)
      (log/info "Wrote" total "patch file(s)"))))

;; ---------------------------------------------------------------------------
;; Attachment batch fetch (shared by text and event exports)
;; ---------------------------------------------------------------------------

(defn- batch-fetch-attachments
  "Fetch attachment data for a seq of reports. Returns {message-id -> att-email}."
  [reports]
  (let [db (ctx-db)]
    (into {}
          (keep (fn [report]
                  (let [mid (:report/message-id report)]
                    (when-let [att (fetch-attachment-data db mid)]
                      [mid (:report/email att)]))))
          reports)))

(defn dump-text!
  "Export text attachments (text/plain, text/x-log) to text/<mid-hash>/."
  [reports text-dir]
  (let [txt-reports (filter :report/has-text-attachments reports)
        att-cache   (batch-fetch-attachments txt-reports)
        total       (reduce (fn [n report]
                              (let [txt-atts (published-text-attachments
                                              (:email/attachments (get att-cache (:report/message-id report))))]
                          (if (seq txt-atts)
                            (let [h   (mid-hash (:report/message-id report))
                                  dir (io/file text-dir h)]
                              (.mkdirs dir)
                              (doseq [[att nm] txt-atts]
                                (spit (io/file dir nm) (:attachment/data att)))
                              (+ n (count txt-atts)))
                            n)))
                      0
                      txt-reports)]
    (when (pos? total)
      (log/info "Wrote" total "text file(s)"))))

;; ---------------------------------------------------------------------------
;; Event (ICS) export
;; ---------------------------------------------------------------------------

(defn- ics-announcements
  "Announcements flagged (at ingest) as carrying ICS content."
  [reports]
  (filter #(and (= :announcement (:report/type %)) (:report/has-ics %)) reports))

(defn dump-events!
  "Export individual .ics files to events/<mid-hash>/ for announcements with ICS."
  [reports events-dir]
  (let [ics-reports (ics-announcements reports)
        att-cache   (batch-fetch-attachments ics-reports)
        total       (reduce (fn [n report]
                              (let [files (event-ics-files
                                           report (get att-cache (:report/message-id report)))]
                          (if (seq files)
                            (let [h   (mid-hash (:report/message-id report))
                                  dir (io/file events-dir h)]
                              (.mkdirs dir)
                              (doseq [{:keys [basename content]} files]
                                (spit (io/file dir basename) content))
                              (+ n (count files)))
                            n)))
                      0
                      ics-reports)]
    (when (pos? total)
      (log/info "Wrote" total "ICS event file(s)"))))

(defn- report-vcal-blocks
  "Extract {:vevents [...] :vtimezones [...]} (CRLF-normalized) from a
  report's ICS sources: every .ics attachment plus the inline body.  The
  inline body is read through `email-body-text` so detection and
  extraction agree on what counts as body content."
  [att-email]
  (let [ics-texts (conj (->> (:email/attachments att-email)
                             (filter #(and (ics-file? (:attachment/filename %))
                                           (:attachment/data %)))
                             (mapv :attachment/data))
                        (email-body-text att-email))]
    {:vevents    (mapcat extract-vevents ics-texts)
     :vtimezones (mapcat extract-vtimezones ics-texts)}))

(defn dump-events-ics!
  "Export combined ICS calendars for announcements with VEVENT content:
   announcements.ics (all), -open.ics, -closed.ics.  Attachments are
   fetched once; VEVENTs are deduplicated by UID (highest SEQUENCE wins)
   and the VTIMEZONE definitions they reference are carried along."
  [reports events-dir source-name]
  (let [events    (ics-announcements reports)
        att-cache (batch-fetch-attachments events)
        tagged    (mapv (fn [r]
                          (assoc (report-vcal-blocks
                                  (get att-cache (:report/message-id r)))
                                 :closed? (boolean (:report/closed r))))
                        events)
        write!    (fn [basename cal-name recs]
                    (let [vevents (dedupe-vevents (mapcat :vevents recs))]
                      (when-let [doc (build-vcalendar
                                      (str source-name " " cal-name)
                                      vevents
                                      (dedupe-vtimezones (mapcat :vtimezones recs)))]
                        (let [filename (str events-dir "/" basename)]
                          (spit filename doc)
                          (log/info "Wrote" (count vevents) "VEVENT(s) to" filename)))))]
    (write! "announcements.ics"        "events"          tagged)
    (write! "announcements-open.ics"   "events (open)"   (remove :closed? tagged))
    (write! "announcements-closed.ics" "events (closed)" (filter :closed? tagged))))

(defn dump-html!
  "Generate the index.html shell for a single source.  The shell is
  data-independent: bone-index.clj reads only source metadata from
  all-open.json, and the client fetches the reports at runtime."
  [base-dir reports-dir cli-args]
  (let [json-file (str reports-dir "/all-open.json")]
    (apply process/shell "bb" "scripts/bone-index.clj"
           "-o" (str base-dir "/index.html")
           "--json" json-file
           "--dir" reports-dir
           cli-args)))

(defn dump-stats!
  "Generate stats for a single source."
  [base-dir reports-dir source-name format cli-args]
  (let [dir      (if (= format "html") base-dir reports-dir)
        out-file (str dir (if (= format "html") "/data.html" "/stats.json"))]
    (apply process/shell "bb" "scripts/bone-stats.clj"
           (if (= format "html") "html" "json")
           "-o" out-file
           "-n" source-name
           cli-args)))

(defn dump-docs!
  "Generate docs.html for a single source."
  [base-dir source-name cli-args]
  (apply process/shell "bb" "scripts/bone-docs.clj"
         "-o" (str base-dir "/docs.html")
         "--dir" base-dir
         "-n" source-name
         cli-args))

;; ---------------------------------------------------------------------------
;; Per-type export
;; ---------------------------------------------------------------------------

(def default-export-formats #{"json" "org" "rss"})

(defn- resolve-export-formats
  "Return the set of export formats for a source.
  Per-source :export-formats in source-map, or the global default."
  [source-name source-map]
  (or (get-in source-map [source-name :export-formats])
      default-export-formats))

;; Export scope: the 5-tuple {:reports :reports-dir :source-name
;; :source-map :maintainers-map} that every dump-* orchestrator
;; consumes.  Built once in `export-source!` and propagated as a map
;; to avoid positional-argument errors.

(defn- dump-typed-formats!
  "Write scope's reports in every format enabled by `fmts`: JSON
  (when `fmts \"json\"` or `:json-always?`), RSS (when `fmts \"rss\"`),
  Org (when `fmts \"org\"`).  `basename` is the file stem (no
  extension); `label` is the human title used in RSS/Org headers."
  [{:keys [reports reports-dir source-name source-map maintainers-map]}
   fmts basename label
   & {:keys [json-always? counts]}]
  (when (or json-always? (fmts "json"))
    (dump-json! reports reports-dir source-name source-map maintainers-map
                (str basename ".json") counts))
  (when (fmts "rss")
    (dump-rss! reports reports-dir source-name source-map maintainers-map
               (str basename ".xml") label))
  (when (fmts "org")
    (dump-org! reports reports-dir source-name source-map maintainers-map
               (str basename ".org") label)))

(defn- dump-slice!
  "dump-typed-formats! for the `reports` slice of scope; an empty
  slice gets no file."
  [scope reports fmts basename label]
  (when (seq reports)
    (dump-typed-formats! (assoc scope :reports reports) fmts basename label)))

(defn- dump-per-type!
  "Export per-type JSON, Org, and RSS files for all report types
  present."
  [{:keys [reports] :as scope} fmts]
  (doseq [rtype report-types
          :let  [plural (type->plural rtype)]]
    (dump-slice! scope (filter-reports reports {:type rtype}) fmts plural plural)))

(defn dump-events-filtered!
  "Export events.{json,org,xml} (open) and events-closed.{json,org,xml}
  (closed) for announcements that have ICS content, in the formats
  enabled by `fmts`."
  [{:keys [reports] :as scope} fmts]
  (let [events (ics-announcements reports)]
    (dump-slice! scope (open-reports events) fmts "events" "events")
    (dump-slice! scope (filter :report/closed events) fmts
                 "events-closed" "events (closed)")))

(defn- dump-open-closed!
  "Export open/closed split files and meta.json with summary counts.
  all-open.json is loaded by index.html on first paint (fast).
  all-closed.json is lazy-loaded when user deactivates the Open filter.
  meta.json is the per-source manifest: summary counts, report and
  stats file lists, maintainers.
  Produces per-type -open and -closed files in all enabled formats."
  [{:keys [reports reports-dir source-name source-map] :as scope} fmts]
  (let [open        (vec (open-reports reports))
        closed      (vec (filter :report/closed reports))
        counts      {:total        (count reports)
                     :open-count   (count open)
                     :closed-count (count closed)}
        by-type     (group-by :report/type reports)
        type-counts (into {}
                          (map (fn [[t rs]]
                                 [(name t) {:total  (count rs)
                                            :open   (count (remove :report/closed rs))
                                            :closed (count (filter :report/closed rs))}]))
                          by-type)
        json?       (boolean (fmts "json"))
        ;; Authoritative list of JSON files holding reports, so consumers
        ;; (e.g. gnaw --add-source) can tell them apart from meta.json,
        ;; votes.json and stats.json. Mirrors what dump-json!/dump-per-type!/
        ;; dump-open-closed! actually write for this source.
        reports-files (vec (concat
                            (when json? ["all.json"])
                            ;; always written (json-always? in dump-typed-formats!)
                            ["all-open.json" "all-closed.json"]
                            (when json?
                              (for [rtype report-types
                                    :let  [plural   (type->plural rtype)
                                           typed    (get by-type rtype)
                                           t-open   (filter-reports open {:type rtype})
                                           t-closed (filter-reports closed {:type rtype})]
                                    f     (cond-> []
                                            (seq typed)    (conj (str plural ".json"))
                                            (seq t-open)   (conj (str plural "-open.json"))
                                            (seq t-closed) (conj (str plural "-closed.json")))]
                                f))))
        generated   (str (java.util.Date.))
        meta-data   (merge counts
                           {:bone-format   bone-format
                            :source        source-name
                            :generated     generated
                            :by-type       type-counts
                            :reports-files reports-files
                            ;; JSON file(s) holding the data.html view model
                            ;; (KPIs + chart specs); the data.html shell reads
                            ;; this list to know what to fetch.
                            :stats-files   ["stats.json"]
                            :maintainers   (vec (map-indexed
                                                 (fn [i email] {:email email :lead? (zero? i)})
                                                 (periods/current-maintainers
                                                  (get source-map source-name))))}
                          (source-metadata source-name source-map))]
    (spit (str reports-dir "/meta.json")
          (json/generate-string meta-data {:pretty true}))
    (log/info "Wrote meta.json")
    ;; Self-contained config.edn so anyone can reproduce this dashboard on
    ;; their own copy of the mail (linked from docs.html under Configuration).
    (when-let [cfg-edn (reproducible-config-str (ctx-config) source-name)]
      (spit (str reports-dir "/config.edn") cfg-edn)
      (log/info "Wrote config.edn"))
    ;; No timestamp in all-open.json (index.html reads it from
    ;; meta.json): the file index.html loads first stays byte-stable
    ;; while the open reports do not change.
    (dump-typed-formats! (assoc scope :reports open) fmts "all-open" "open reports"
                         :json-always? true :counts counts)
    (dump-typed-formats! (assoc scope :reports closed) fmts "all-closed" "closed reports"
                         :json-always? true :counts counts)
    (doseq [rtype report-types
            :let  [plural (type->plural rtype)]]
      (dump-slice! scope (filter-reports open {:type rtype}) fmts
                   (str plural "-open") (str plural " (open)"))
      (dump-slice! scope (filter-reports closed {:type rtype}) fmts
                   (str plural "-closed") (str plural " (closed)")))))

;; ---------------------------------------------------------------------------
;; Root index -- public/index.html listing all sources
;; ---------------------------------------------------------------------------

(defn- load-source-meta
  "Read reports/meta.json for a source dir, or nil on failure."
  [base-dir]
  (let [f (io/file base-dir "reports" "meta.json")]
    (when (.exists f)
      (try (json/parse-string (slurp f) true)
           (catch Exception _ nil)))))

(defn- root-index-row
  [{:keys [name slug formats total open closed list-archive]}]
  [:tr
   [:td [:a {:href (str slug "/index.html")} name]
    (when list-archive
      (list " " [:a.archive {:href list-archive :title "List archive"} "↗"]))]
   [:td.num open]
   [:td.num closed]
   [:td.num total]
   [:td.num.feeds
    (interpose " · "
               (cond-> []
                 (formats "rss")  (conj [:a {:href (str slug "/reports/all.xml")} "RSS"])
                 (formats "json") (conj [:a {:href (str slug "/reports/all.json")} "JSON"])))]])

(defn dump-root-index!
  "Generate public/index.html listing all exported sources.
  Reads each source's reports/meta.json for summary counts.
  Feed links honor each source's effective :export-formats so the
  index never points at files the export does not produce."
  [source-names source-map]
  (let [rows (for [src-name source-names
                   :let     [slug     (slugify src-name)
                             base-dir (str "public/" slug)
                             meta     (load-source-meta base-dir)]
                   :when    meta]
               {:name         src-name
                :slug         slug
                :formats      (resolve-export-formats src-name source-map)
                :total        (or (:total meta) 0)
                :open         (or (:open-count meta) 0)
                :closed       (or (:closed-count meta) 0)
                :list-archive (:list-archive meta)
                :base-url     (:base-url meta)})
        ;; RSS autodiscovery: one link per source, main feed only.
        ;; :base-url is where the source directory itself is served.
        feed-links (for [{:keys [name slug formats base-url]} rows
                         :when (formats "rss")]
                     {:href  (if (str/blank? base-url)
                               (str slug "/reports/all.xml")
                               (feed-url base-url "reports/all.xml"))
                      :title (str "BONE " name " reports")})
        page
        (str
         "<!DOCTYPE html>\n"
         (h/html
          [:html {:lang "en"}
           (head-hiccup {:title "BONE - Sources"
                         :feeds feed-links
                         :css   (str "table{margin-top:1.5rem}"
                                     "td.num,th.num{text-align:right}"
                                     "a.archive{font-size:0.82rem;margin-left:0.4rem;opacity:0.7}"
                                     ".feeds{font-size:0.82rem;white-space:nowrap}"
                                     theme-toggle-css footer-css)})
           [:body
            [:main.container
             (nav-bar "BONE" nil)
             [:table
              [:thead [:tr [:th "Source"] [:th.num "Open"] [:th.num "Closed"]
                       [:th.num "Total"] [:th.num "Feeds"]]]
              [:tbody (map root-index-row rows)]]
             (bone-footer {:feeds false})
             [:script (h/raw (wrap-js theme-toggle-js))]]]]))
        ;; Written beside public/<slug>/, outside any staging dir: leave
        ;; an unchanged index (and its mtime) alone.
        tmp   (io/file "public/.index.html.tmp")
        index (io/file "public/index.html")]
    (spit-html (str tmp) page)
    (if (and (.exists index) (same-content? tmp index))
      (io/delete-file tmp)
      (do (move-dir! tmp index)
          (log/info "Wrote public/index.html with" (count rows) "source(s)")))))

(defn export-source!
  "Export a single source: the formats :export-formats enables for it,
  plus all-open.json and all-closed.json (used by index.html) always."
  [reports base-dir source-name source-map maintainers-map cli-extra]
  (let [reports-dir (str base-dir "/reports")
        patches-dir (str base-dir "/patches")
        events-dir  (str base-dir "/events")
        text-dir    (str base-dir "/text")
        _           (doseq [d [reports-dir patches-dir events-dir text-dir]]
                      (.mkdirs (io/file d)))
        ef          (resolve-export-formats source-name source-map)
        scope       {:reports         reports
                     :reports-dir     reports-dir
                     :source-name     source-name
                     :source-map      source-map
                     :maintainers-map maintainers-map}]
    (when (ef "json") (dump-json! reports reports-dir source-name source-map maintainers-map))
    (when (ef "json") (dump-votes! reports reports-dir))
    (when (ef "rss")  (dump-rss!  reports reports-dir source-name source-map maintainers-map))
    (when (ef "org")  (dump-org!  reports reports-dir source-name source-map maintainers-map))
    (dump-per-type! scope ef)
    (dump-open-closed! scope ef)
    (dump-patches! reports patches-dir)
    (dump-text! reports text-dir)
    (dump-events! reports events-dir)
    (dump-events-filtered! scope ef)
    (dump-events-ics! reports events-dir source-name)
    (dump-stats! base-dir reports-dir source-name "json" cli-extra)
    (dump-docs! base-dir source-name cli-extra)
    (dump-html! base-dir reports-dir cli-extra)
    (dump-stats! base-dir reports-dir source-name "html" cli-extra)))

;; ---------------------------------------------------------------------------
;; Main
;; ---------------------------------------------------------------------------

(def formats
  "\"all\" exports every source in every format; \"root\" only
  regenerates public/index.html."
  #{"all" "root"})

(defn- validate-opts!
  "Exit with status 1 on an unknown format, an out-of-range -p/-s, or a
  -n naming no configured source."
  [{:keys [format source-name min-priority min-status]} source-map]
  (when-not (formats format)
    (log/error "Unknown format:" format)
    (log/error "Formats: all root")
    (System/exit 1))
  (when (and min-priority (not (#{1 2 3} min-priority)))
    (log/error "Invalid --min-priority:" min-priority "(must be 1, 2, or 3)")
    (System/exit 1))
  (when (and min-status (not (<= 1 min-status 7)))
    (log/error "Invalid --min-status:" min-status "(must be 1-7)")
    (System/exit 1))
  (when (and source-name (not (contains? source-map source-name)))
    (log/error "No source named" (str "'" source-name "'"))
    (log/error "Available:" (str/join ", " (keys source-map)))
    (System/exit 1)))

(defn- up-to-date?
  "True when the last full export already published the current
  state.  The database (:meta/last-modified) and config.edn are not
  newer than it, and it ran today (UTC): awaiting flags,
  --closed-retention and the current maintainers of :periods depend
  on the date, not on a transaction."
  [db ^java.util.Date run-started]
  (let [^java.util.Date last-export   (get-last-export)
        ^java.util.Date last-modified (get-last-modified db)
        config-file (io/file (or (System/getenv "BONE_CONFIG") "config.edn"))]
    (boolean
     (and last-export last-modified
          (not (.after last-modified last-export))
          (<= (.lastModified config-file) (.getTime last-export))
          (= (format-date-iso last-export) (format-date-iso run-started))))))

(defn- publish-source!
  "Export one source into a fresh staging dir, then swap it into
  public/<slug>.  Returns nil when the source has no reports and no
  previous export, else the relative paths of the files that are new,
  changed or gone (see `keep-unchanged-mtimes!`)."
  [{:keys [source-map maintainers-map all-reps cli-tf drop-cutoff cli-extra
           min-priority min-status]}
   src-name]
  (let [reports   (filter-reports all-reps {:source       src-name
                                            :min-priority min-priority
                                            :min-status   min-status})
        rt        (get-in source-map [src-name :report-types])
        reports   (if rt (filter #(contains? rt (:report/type %)) reports) reports)
        reports   (if drop-cutoff (drop-old-closed reports drop-cutoff) reports)
        reports   (filter-by-topics reports cli-tf)
        slug      (slugify src-name)
        staging   (str "public/.staging-" slug)
        final-dir (str "public/" slug)]
    (if (and (empty? reports) (not (.exists (io/file final-dir))))
      (log/info "No reports for source" (str "'" src-name "'")
                "and no previous export, skipping.")
      (do
        (log/info (str "[" src-name "] " (count reports) " report(s)"
                       " (" (count (open-reports reports)) " open)"))
        (try
          (delete-dir! (io/file staging))
          (export-source! reports staging src-name
                          source-map maintainers-map cli-extra)
          (let [changed (keep-unchanged-mtimes! staging final-dir)]
            (atomic-swap-dir! staging final-dir)
            changed)
          (catch Exception e
            (log/error e "Export failed for" src-name "-- cleaning up staging dir")
            (delete-dir! (io/file staging))
            (throw e)))))))

(def ^:private report-data-files
  "Always written, whatever :export-formats says, and holding every
  report between them: one of them changes iff a report did."
  #{"reports/all-open.json" "reports/all-closed.json"})

(defn- notify-exported!
  "Cron notification: one stderr line naming the sources whose reports
  changed (\"Wrote ...\" progress goes to stdout).  `changes` maps each
  exported source to the paths `publish-source!` returned; a run that
  only refreshed timestamps or statistics stays silent."
  [changes]
  (let [srcs (keep (fn [[src paths]] (when (some report-data-files paths) src))
                   changes)]
    (when (seq srcs)
      (binding [*out* *err*]
        (println (str "bone: exported " (str/join ", " srcs)))))))

(defn -main [& args]
  (let [{:keys [format source-name min-priority min-status theme page-size closed-retention
                topics-filter html-columns html-columns-sort force-all?]
         :as opts}
        (update (parse-cli-args args) :format #(or % "all"))
        config     (load-config)
        source-map (build-source-map config)
        _          (validate-opts! opts source-map)
        ;; -p/-s/--topics-filter publish a partial dashboard, -n a
        ;; single source: such a run is never skipped and never counts
        ;; as the last full export.
        filtered?  (boolean (and (not= format "root")
                                 (or min-priority min-status topics-filter)))
        full?      (and (= format "all") (not filtered?) (nil? source-name))
        conn       (d/get-conn (db-path config) bone-schema {:wal? false})]
    (try
      (let [;; Watermark for save-last-export!: taken *before* the DB snapshot,
            ;; otherwise daemon transactions racing with this export would fall
            ;; before the saved watermark and be missed by the next run.
            run-started (java.util.Date.)
            db          (d/db conn)]
        ;; Dropped before publishing, so that a failed run is covered too:
        ;; the next run must replace the partial dashboard.
        (when filtered?
          (clear-last-export!)
          (log/info "Filtered export: the next run will not be skipped."))
        (if (and full? (not force-all?) (up-to-date? db run-started))
          (log/info "Nothing changed since last export, skipping.")
          (let [effective-theme (or theme (:theme config))
                _               (when effective-theme (set-theme! effective-theme))
                source-names    (if source-name
                                  [source-name]
                                  (mapv :name (:sources config)))
                ;; {source-name changed-paths} for the sources published.
                changes
                (if (= format "root")
                  {}
                  (let [votes       (votes-by-report
                                     (d/q '[:find ?r ?val ?voter ?emid ?hdrs
                                            :where
                                            [?v :vote/report ?r]
                                            [?v :vote/value  ?val]
                                            [?v :vote/voter  ?voter]
                                            [?v :vote/email  ?e]
                                            [?e :email/message-id ?emid]
                                            [(get-else $ ?e :email/headers-edn "") ?hdrs]]
                                          db))
                        cli-tf      (resolve-topics-filter topics-filter)
                        drop-cutoff (resolve-closed-retention closed-retention)
                        _           (when cli-tf
                                      (log/info "CLI topics filter:" (str/join ", " cli-tf)))
                        _           (when drop-cutoff
                                      (log/info "Dropping reports closed before" drop-cutoff))
                        ctx         {:source-map      source-map
                                     :maintainers-map (build-maintainers source-map)
                                     :all-reps        (all-reports-by-date db)
                                     :cli-tf          cli-tf
                                     :drop-cutoff     drop-cutoff
                                     ;; Flags forwarded to the index/stats/docs
                                     ;; sub-scripts: an explicit whitelist rebuilt from
                                     ;; the parsed flags (raw-token subtraction used to
                                     ;; strip flags whose value collided, e.g. with the
                                     ;; format name).
                                     :cli-extra       (cond-> []
                                                        effective-theme   (into ["--html-theme" effective-theme])
                                                        page-size         (into ["--html-page-size" (str page-size)])
                                                        html-columns      (into ["--html-columns" html-columns])
                                                        html-columns-sort (into ["--html-columns-sort" html-columns-sort]))
                                     :min-priority    min-priority
                                     :min-status      min-status}]
                    (binding [*export-ctx* (build-export-ctx db votes config)]
                      (into {}
                            (keep (fn [src-name]
                                    (when-let [changed (publish-source! ctx src-name)]
                                      [src-name changed])))
                            source-names))))]
            ;; Always list every configured source: source-names is narrowed
            ;; to one entry by -n, and the root index must not shrink to it
            ;; (the :when meta filter drops never-exported sources anyway).
            (when (or (= format "root") (seq changes))
              (dump-root-index! (mapv :name (:sources config)) source-map))
            (notify-exported! changes)
            (when full?
              (save-last-export! run-started)))))
      (finally
        ;; A dead pod makes d/close throw "Stream closed", which would
        ;; replace the exception that actually aborted the export.
        (try (d/close conn) (catch Exception _ nil))))))

;; Run only when invoked as a script, not when the file is loaded.
(when (= (System/getProperty "babashka.file") *file*)
  (apply -main *command-line-args*))
