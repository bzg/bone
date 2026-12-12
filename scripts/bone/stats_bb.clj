;; Copyright (c) 2026 Bastien Guerry <bzg@gnu.org>
;; SPDX-License-Identifier: EPL-2.0
;; License-Filename: LICENSES/EPL-2.0.txt

(ns bone.stats-bb
  "Per-source statistics: reports/stats.json (the numbers plus the
  KPI cards and chart specs data.html renders) and the data.html
  shell.  Written by bone-export."
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.java.io :as io]
            [hiccup2.core :as h]
            [taoensso.timbre :as log]
            [bone.common :as common]
            [bone.export :refer [report-descendant-count load-mailmap]]
            [bone.common-bb :refer [dq]]
            [bone.html-bb :refer [page-title
                                     bone-footer wrap-js spit-html theme-toggle-js
                                     nav-bar head-hiccup wrap-template source-feeds
                                     parse-org-table]]))

;; ---------------------------------------------------------------------------
;; JS (loaded from resources/ at build time)
;; ---------------------------------------------------------------------------

(def ^:private stats-js (slurp "resources/bone-stats.js"))

;; ---------------------------------------------------------------------------
;; Time helpers
;; ---------------------------------------------------------------------------

(def ^:private day-ms (* 24 60 60 1000))
(def ^:private year-days 365)

(defn- days-ago ^java.util.Date [^java.util.Date now days]
  (java.util.Date. (- (.getTime now) (* days day-ms))))

(defn- within-last-year? [^java.util.Date inst ^java.util.Date now]
  (when inst (.after inst (days-ago now year-days))))

;; Fractional days, for statistical averaging (bone.common/days-between
;; returns whole days).
(defn- days-between-frac [a b]
  (when (and a b)
    (/ (Math/abs (- (.getTime b) (.getTime a)))
       (double day-ms))))

(defn round2 [x]
  (when x (/ (Math/round (* x 100.0)) 100.0)))

(def ^:private ym-formatter
  ;; DateTimeFormatter is immutable and thread-safe, so it can be shared.
  (-> (java.time.format.DateTimeFormatter/ofPattern "yyyy-MM")
      (.withLocale java.util.Locale/ENGLISH)
      (.withZone java.time.ZoneOffset/UTC)))

(defn- date->ym
  "\"yyyy-MM\" (UTC) of a java.util.Date, nil for nil."
  [date]
  (when date (.format ym-formatter (.toInstant ^java.util.Date date))))

(defn last-12-months
  "The 12 \"yyyy-MM\" strings ending with the month of `now`."
  [now]
  (let [[cy cm] (map parse-long (str/split (date->ym now) #"-"))]
    (vec (for [i (range 11 -1 -1)]
           (let [total (+ (* cy 12) (dec cm) (- i))]
             (format "%04d-%02d" (quot total 12) (inc (mod total 12))))))))

;; ---------------------------------------------------------------------------
;; Queries
;; ---------------------------------------------------------------------------

(defn author-dates
  "[author-address date-sent] of the emails of `source-name` sent since
  `since`: who posted when, reports or not."
  [db source-name since]
  (dq '[:find ?addr ?date
        :in $ ?since ?src
        :where
        [?e :email/source ?src]
        [?e :email/author-address ?addr]
        [?e :email/date-sent ?date]
        [(>= ?date ?since)]]
      db since source-name))

;; ---------------------------------------------------------------------------
;; Stat helpers
;; ---------------------------------------------------------------------------

(defn- report-date   [r] (get-in r [:report/email :email/date-sent]))
(defn- report-author [r] (get-in r [:report/email :email/author-address]))
(defn- closed-date   [r] (get-in r [:report/closed :email/date-sent]))
(defn- type-name     [r] (some-> (:report/type r) name))

(def ^:private type-order
  (mapv (comp name :type) common/report-type-spec))

(def ^:private notice-types
  "Types that inform rather than ask: a notice nobody replied to is
  not waiting for an answer."
  #{:announcement :release :change})

(defn median [nums]
  (let [sorted (vec (sort nums))
        n      (count sorted)]
    (when (pos? n)
      (if (odd? n)
        (nth sorted (quot n 2))
        (/ (+ (nth sorted (quot n 2))
              (nth sorted (dec (quot n 2))))
           2.0)))))

(defn- person-key
  "Identity of the person behind `addr`: the mailmap's canonical name
  when it knows the address, else the lower-cased address."
  [mailmap addr]
  (when addr
    (let [lc (str/lower-case addr)]
      (get mailmap lc lc))))

;; ---------------------------------------------------------------------------
;; Stat computations
;; ---------------------------------------------------------------------------

(defn open-closed-ratio [reports]
  (let [closed (count (filter :report/closed reports))
        open   (- (count reports) closed)]
    {:open open :closed closed
     :ratio (when (seq reports)
              (round2 (/ open (double (count reports)))))}))

(defn unanswered
  "Count the open reports nobody replied to, notices aside."
  [reports]
  (count (filter #(and (not (:report/closed %))
                       (not (notice-types (:report/type %)))
                       (zero? (report-descendant-count %)))
                 reports)))

(def age-buckets
  "Ordered [label upper-bound-in-days] pairs; nil means no bound."
  [["<1 month" 30] ["1-3 months" 90] ["3-12 months" year-days] [">1 year" nil]])

(defn- age-bucket [days]
  (some (fn [[label limit]] (when (or (nil? limit) (< days limit)) label))
        age-buckets))

(defn backlog-age
  "Age of the open reports, as {type {bucket-label count}}."
  [reports now]
  (let [aged (for [r reports
                   :when (and (not (:report/closed r)) (report-date r))]
               [(type-name r) (age-bucket (days-between-frac (report-date r) now))])]
    (update-vals (group-by first aged) #(frequencies (map second %)))))

(defn time-to-resolve
  "Days from opening to closing for the resolved reports opened in the
  last 12 months.  The window is on the opening date: on the closing
  date, one cleanup of old reports would swamp the median.  Superseded,
  canceled and expired reports are left out: nobody solved them."
  [reports now]
  (let [resolved (for [r reports
                       :when (and (= :resolved (:report/close-reason r))
                                  (closed-date r)
                                  (within-last-year? (report-date r) now))]
                   [(type-name r) (days-between-frac (report-date r) (closed-date r))])
        med      #(round2 (median (map second %)))]
    (when (seq resolved)
      {:count       (count resolved)
       :median-days (med resolved)
       :by-type     (update-vals (group-by first resolved) med)})))

(defn monthly-flows
  "Reports opened and closed per month and type over the last 12
  months, as {:month :type :opened :closed} maps (empty rows left out)."
  [reports now]
  (let [months (last-12-months now)
        tally  (fn [date-fn]
                 (frequencies
                  (for [r reports
                        :let [m (date->ym (date-fn r))]
                        :when (some #{m} months)]
                    [m (type-name r)])))
        opened (tally report-date)
        closed (tally closed-date)]
    (vec (for [m months, t type-order
               :let [o (get opened [m t] 0)
                     c (get closed [m t] 0)]
               :when (pos? (+ o c))]
           {:month m :type t :opened o :closed c}))))

(defn close-reasons
  "{type {reason count}} over the closed reports."
  [reports]
  (update-vals (group-by type-name (filter :report/closed reports))
               #(frequencies (keep (fn [r] (some-> (:report/close-reason r) name)) %))))

(defn active-people
  "Distinct people per month over the last 12 months: :posting any
  email (`author-dates`, see the query), :reporting opening a report."
  [reports author-dates mailmap now]
  (let [per-month (fn [pairs]
                    (update-vals (group-by first pairs)
                                 #(count (distinct (keep second %)))))
        posting   (per-month (for [[addr date] author-dates]
                               [(date->ym date) (person-key mailmap addr)]))
        reporting (per-month (for [r reports]
                               [(date->ym (report-date r))
                                (person-key mailmap (report-author r))]))]
    (mapv (fn [m] {:month     m
                   :posting   (get posting m 0)
                   :reporting (get reporting m 0)})
          (last-12-months now))))

(defn compute-stats [reports db source-name]
  (let [now (java.util.Date.)]
    {:generated-at      (str now)
     :open-closed-ratio (open-closed-ratio reports)
     :unanswered        (unanswered reports)
     :backlog-age       (backlog-age reports now)
     :time-to-resolve   (time-to-resolve reports now)
     :monthly-flows     (monthly-flows reports now)
     :close-reasons     (close-reasons reports)
     ;; A year and a month back covers the 12 calendar months.
     :active-people     (active-people
                         reports
                         (author-dates db source-name (days-ago now (+ year-days 31)))
                         (load-mailmap)
                         now)}))

;; ---------------------------------------------------------------------------
;; HTML / Vega-Lite rendering
;; ---------------------------------------------------------------------------

(defn vl [title mark data encoding]
  {:$schema  "https://vega.github.io/schema/vega-lite/v5.json"
   :title    title
   :width    "container"
   :mark     mark
   :data     {:values data}
   :encoding encoding})

(def stats-css (slurp "resources/bone-data.css"))

;; Individual chart specs

(def ^:private month-axis
  {:field "month" :type "ordinal" :title nil :axis {:labelAngle -45}})

(defn- by-type-order
  "Sort the keys of a {type-name _} map as the report types are declared."
  [m]
  (filter (set (keys m)) type-order))

(defn chart-flows
  "Diverging stacked bars: opened above the baseline, closed below."
  [flows months]
  (let [data (for [{:keys [month type opened closed]} flows
                   [flow n sign] [["Opened" opened 1] ["Closed" closed -1]]
                   :when (pos? n)]
               {"month" month "type" type "flow" flow "count" n "signed" (* sign n)
                "rank" (.indexOf ^java.util.List type-order type)})]
    (vl "Reports opened (up) and closed (down) per month" {:type "bar"} (vec data)
        {:x       (assoc month-axis :scale {:domain months})
         :y       {:field "signed" :type "quantitative" :title "Closed | Opened"
                   :axis  {:labelExpr "abs(datum.value)"}}
         :color   {:field "type" :type "nominal" :title "Type"
                   :scale {:domain (vec (filter (set (map :type flows)) type-order))}}
         :order   {:field "rank"}
         :tooltip [{:field "month"} {:field "type"} {:field "flow"} {:field "count"}]})))

(defn chart-backlog-age
  "Stacked bars per type, one segment per age bucket, oldest on top."
  [by-type]
  (let [labels (mapv first age-buckets)
        data   (for [t (by-type-order by-type)
                     [rank label] (map-indexed vector labels)
                     :let [n (get-in by-type [t label] 0)]
                     :when (pos? n)]
                 {"type" t "age" label "count" n "rank" rank})]
    (vl "Age of open reports" {:type "bar"} (vec data)
        {:x       {:field "type" :type "nominal" :title nil
                   :sort  (vec (by-type-order by-type)) :axis {:labelAngle 0}}
         :y       {:field "count" :type "quantitative" :title "Open reports"}
         :color   {:field "age" :type "nominal" :title "Age"
                   :scale {:domain labels}}
         :order   {:field "rank"}
         :tooltip [{:field "type"} {:field "age"} {:field "count"}]})))

(defn chart-close-reasons
  "Share of each close reason per type (types differ too much in
  volume for raw counts to compare)."
  [reasons]
  (let [order ["resolved" "superseded" "canceled" "expired"]
        data  (for [t (by-type-order reasons)
                    [rank reason] (map-indexed vector order)
                    :let [n (get-in reasons [t reason] 0)]
                    :when (pos? n)]
                {"type" t "reason" (str/capitalize reason) "count" n "rank" rank})]
    (vl "How reports get closed" {:type "bar"} (vec data)
        {:x       {:field "type" :type "nominal" :title nil
                   :sort  (vec (by-type-order reasons)) :axis {:labelAngle 0}}
         :y       {:field "count" :type "quantitative" :stack "normalize"
                   :title "Share of closed reports" :axis {:format "%"}}
         :color   {:field "reason" :type "nominal" :title "Close reason"
                   :scale {:domain (mapv str/capitalize order)}}
         :order   {:field "rank"}
         :tooltip [{:field "type"} {:field "reason"} {:field "count"}]})))

(defn chart-people [people]
  (let [data (for [{:keys [month posting reporting]} people
                   [role n] [["Posting" posting] ["Opening reports" reporting]]]
               {"month" month "role" role "count" n})]
    (vl "Active people per month" {:type "line" :point true :tooltip true} (vec data)
        {:x     month-axis
         :y     {:field "count" :type "quantitative" :title "People"}
         :color {:field "role" :type "nominal" :title nil
                 :scale {:domain ["Posting" "Opening reports"]}}})))

;; ---------------------------------------------------------------------------
;; data.org rendering
;; ---------------------------------------------------------------------------

(defn- strip-dead-data-links
  "Remove individual org links [[target][label]] whose file does not exist.
  Cleans up leftover separators (', ')."
  [line out-dir]
  (let [replaced (str/replace
                  line
                  #"\[\[([^\]]+)\]\[([^\]]+)\]\]"
                  (fn [[whole target _label]]
                    (if (.exists (io/file out-dir target))
                      whole
                      "")))
        ;; Clean up separators left by removed links
        cleaned (-> replaced
                    (str/replace #",\s*,+" ",")
                    (str/replace #"\|\s*," "| ")
                    (str/replace #",\s*\|" " |")
                    ;; Clean cells that only have commas/spaces left
                    (str/replace #"\|\s*,\s*\|" "| |")
                    (str/replace #"\|\s+,\s*$" "| "))]
    cleaned))

(defn render-data-section
  "Render resources/data.org as an HTML section, filtering dead links.
  A row that had links and lost them all is dropped."
  [out-dir]
  (let [link?    #(re-find #"\[\[" %)
        filtered (->> (str/split-lines (slurp "resources/data.org"))
                      (filter #(str/starts-with? (str/trim %) "|"))
                      (keep (fn [line]
                              (if (link? line)
                                (let [stripped (strip-dead-data-links line out-dir)]
                                  (when (link? stripped) stripped))
                                line))))]
    (when (seq filtered)
      (str "<h3>Available data</h3>\n"
           (parse-org-table filtered)))))

;; ---------------------------------------------------------------------------
;; HTML assembly
;; ---------------------------------------------------------------------------

;; View model: KPIs and chart specs, derived from the computed stats
;; and written into stats.json alongside the raw numbers.

(defn human-days
  "Compact duration for a KPI card: \"7.2d\", \"38d\", \"5mo\", \"3.5y\"."
  [days]
  (cond
    (< days 10)              (str (/ (Math/round (* days 10.0)) 10.0) "d")
    (< days 60)              (str (Math/round (double days)) "d")
    (< days (* 2 year-days)) (str (Math/round (/ days 30.44)) "mo")
    :else                    (str (/ (Math/round (* 10.0 (/ days 365.25))) 10.0) "y")))

(defn view-kpis
  "Ordered KPI cards as {:v value :l label :s sub?} maps, nil-filtered."
  [stats]
  (let [{:keys [open-closed-ratio unanswered monthly-flows time-to-resolve]} stats
        pct #(when % (str (Math/round (* 100.0 %)) "%"))]
    (filterv some?
      [{:v (:open open-closed-ratio) :l "Open reports"
        :s (some-> (pct (:ratio open-closed-ratio)) (str " of all reports"))}
       {:v unanswered :l "Unanswered" :s "open, no reply yet"}
       ;; Same window as the flows chart: the 12 calendar months.
       (let [opened (reduce + (map :opened monthly-flows))
             closed (reduce + (map :closed monthly-flows))]
         {:v (format "%+d" (- opened closed)) :l "Backlog change (last 12 months)"
          :s (str opened " opened, " closed " closed")})
       (when time-to-resolve
         {:v (human-days (:median-days time-to-resolve))
          :l "Median time to resolve (opened in the last 12 months)"
          :s (str/join ", " (for [t (by-type-order (:by-type time-to-resolve))]
                              (str t " " (human-days (get-in time-to-resolve [:by-type t])))))})])))

(defn view-charts
  "Ordered Vega-Lite chart specs as {:id dom-id :spec spec} maps,
  nil-filtered."
  [stats]
  (let [{:keys [monthly-flows backlog-age close-reasons active-people]} stats]
    (filterv some?
      [(when (seq monthly-flows)
         {:id "chart-flows" :spec (chart-flows monthly-flows (mapv :month active-people))})
       (when (seq backlog-age)
         {:id "chart-age" :spec (chart-backlog-age backlog-age)})
       (when (seq close-reasons)
         {:id "chart-reasons" :spec (chart-close-reasons close-reasons)})
       {:id "chart-people" :spec (chart-people active-people)}])))

(defn render-shell
  "Static data.html shell: nav, empty KPI/chart containers, the JS-less
  \"Available data\" table, and the scripts.  Carries no report data --
  bone-stats.js fetches stats.json (via meta.json) and fills it in, so the
  file stays byte-stable across data-only changes."
  [out-dir source-name {:keys [website base-url]}]
  (let [title        (page-title "Data" source-name)
        has-ical?    (.exists (io/file out-dir "events" "announcements.ics"))
        feeds        (source-feeds (str (io/file out-dir "reports")) source-name base-url)
        data-section (render-data-section out-dir)
        scripts      (list [:script {:src "https://cdn.jsdelivr.net/npm/vega@5/build/vega.min.js"}]
                           [:script {:src "https://cdn.jsdelivr.net/npm/vega-lite@5/build/vega-lite.min.js"}]
                           [:script {:src "https://cdn.jsdelivr.net/npm/vega-embed@6/build/vega-embed.min.js"}]
                           [:script (h/raw (wrap-js theme-toggle-js))]
                           [:script (h/raw (wrap-js stats-js))])
        ;; Injected only when JS runs (wrap-template).  JS-less browsers skip
        ;; <script> bodies, so the page reduces to <noscript><h1></h1></noscript>
        ;; + the Available-data table.
        tpl-nav      (str (h/html (nav-bar (page-title "Data" nil) "data"
                                           {:source source-name
                                            :source-href website}))
                          "\n<p class=\"meta\" id=\"generated-at\"></p>\n")
        tpl-stats    (str (h/html [:section.stats-section
                                   [:h3 "Statistics"]
                                   [:div#kpi-area.kpis]
                                   [:div#chart-grid.grid]]))
        tpl-footer   (str (h/html (bone-footer {:ical has-ical?
                                                :website website
                                                :source source-name})))]
    (str
     "<!DOCTYPE html>\n"
     (h/html
      [:html {:lang "en" :data-theme "light"}
       (head-hiccup {:title title :css stats-css :feeds feeds :extra scripts})
       [:body
        [:noscript [:h1 title]]
        [:main.container
         (h/raw (wrap-template "tpl-nav" tpl-nav))
         ;; Available data: always visible -- the only content rendered for JS-less browsers.
         (when data-section (h/raw data-section))
         (h/raw (wrap-template "tpl-stats" tpl-stats))]
        (h/raw (wrap-template "tpl-footer" tpl-footer))]]))))

(defn write-stats-json!
  "Write reports/stats.json for `source-name`: `reports` are its
  reports as bone-export pulled them."
  [out-file db source-name reports]
  (let [stats   (compute-stats reports db source-name)
        ;; The data.html view model; the raw stat keys stay for other
        ;; consumers.
        payload (assoc stats :kpis   (view-kpis stats)
                             :charts (view-charts stats))]
    (spit out-file (json/generate-string payload {:pretty true}))
    (log/info "Wrote" out-file "(JSON," (count reports) "reports)")))

(defn write-data-html!
  "Write the data.html shell under `base-dir` (see `render-shell`).
  Run after the data files, which the shell links to when they exist."
  [out-file base-dir source-name source-cfg]
  (spit-html out-file (render-shell base-dir source-name
                                    (select-keys source-cfg [:website :base-url])))
  (log/info "Wrote shell" out-file))
