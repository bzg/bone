;; Copyright (c) 2026 Bastien Guerry <bzg@gnu.org>
;; SPDX-License-Identifier: EPL-2.0
;; License-Filename: LICENSES/EPL-2.0.txt

(ns bone.ics
  "iCalendar (RFC 5545) helpers: attachment and inline detection,
  VEVENT/VTIMEZONE extraction and deduplication, and VCALENDAR assembly.
  Reading and writing are those of ical-clj; a component is the map it
  parses: {:name :vevent :properties [...] :components [...]}.  Pure,
  shared JVM/bb."
  (:require [clojure.string :as str]
            [dk.simongray.ical :as ical]))

;; ---------------------------------------------------------------------------
;; Detection
;; ---------------------------------------------------------------------------

(defn ics-file?
  "True when filename looks like an ICS calendar file."
  [filename]
  (boolean (and filename (re-find #"(?i)\.ics$" filename))))

(defn has-ics-attachment?
  "True when any attachment has a .ics filename."
  [attachments]
  (boolean (some #(ics-file? (:attachment/filename %)) attachments)))

(defn has-inline-ics?
  "True when body text contains inline ICS/VCALENDAR content."
  [body-text]
  ;; Names are case-insensitive (RFC 5545 section 2).
  (boolean (and body-text
                (re-find #"(?i)BEGIN:VCALENDAR" body-text)
                (re-find #"(?i)BEGIN:VEVENT" body-text))))

;; ---------------------------------------------------------------------------
;; Parsing and assembly
;; ---------------------------------------------------------------------------

(defn normalize-ics-eol
  "Normalize line endings to CRLF as required by RFC 5545.  Lone LF, lone
  CR, and existing CRLF all collapse to a single CRLF.  Nil-safe."
  [s]
  (when s (str/replace s #"\r\n?|\n" "\r\n")))

(defn- extract-components
  "The components named k found in ICS text: those of every VCALENDAR,
  and those written outside any.  Text around the calendar, as in a
  mail body, is skipped.  Nil when there is none."
  [k text]
  ;; Most mail bodies hold no calendar: do not parse those.
  (when (and text (re-find (re-pattern (str "(?i)BEGIN:" (name k))) text))
    (seq (mapcat (fn [c]
                   (cond (= :vcalendar (:name c)) (ical/components c k)
                         (= k (:name c))          [c]))
                 (ical/parse-all text)))))

(defn extract-vevents
  "Extract the VEVENT components from ICS text."
  [text]
  (extract-components :vevent text))

(defn extract-vtimezones
  "Extract the VTIMEZONE components from ICS text."
  [text]
  (extract-components :vtimezone text))

(defn ics-property
  "Value of the property k (a keyword: :uid) of a component, its own and
  not that of a component inside it, or nil.  A string is trimmed."
  [component k]
  (let [v (ical/value component k)]
    (if (string? v) (str/trim v) v)))

(defn- vevent-sequence
  "SEQUENCE number of a VEVENT (0 when absent or unparseable)."
  [vevent]
  (let [n (ics-property vevent :sequence)]
    (if (integer? n) n 0)))

(defn dedupe-vevents
  "Deduplicate VEVENTs, preserving first-seen order.  Those with a UID
  are correlated by [UID, RECURRENCE-ID], keeping the highest SEQUENCE;
  RECURRENCE-ID is part of the key so per-occurrence overrides of a
  recurring event (same UID, distinct RECURRENCE-ID) survive rather than
  collapsing into the master.  Those without a UID cannot be correlated,
  so they are deduplicated only when identical -- the component itself
  is the key."
  [vevents]
  (let [vkey (fn [v] (if-let [uid (ics-property v :uid)]
                       [uid (ics-property v :recurrence-id)]
                       v))
        best (reduce (fn [m v]
                       (let [k (vkey v)]
                         (if (and (m k) (>= (vevent-sequence (m k)) (vevent-sequence v)))
                           m
                           (assoc m k v))))
                     {} vevents)]
    ;; distinct preserves first-seen key order.
    (mapv best (distinct (map vkey vevents)))))

(defn dedupe-vtimezones
  "Keep one VTIMEZONE per TZID, first-seen.  VTIMEZONEs without a TZID are
  dropped -- a TZID is mandatory and an anonymous one is unreferenceable."
  [vtimezones]
  (->> vtimezones
       (filter #(ics-property % :tzid))
       (reduce (fn [[acc seen] vtz]
                 (let [tzid (ics-property vtz :tzid)]
                   (if (seen tzid)
                     [acc seen]
                     [(conj acc vtz) (conj seen tzid)])))
               [[] #{}])
       first))

(defn build-vcalendar
  "Assemble a complete VCALENDAR document (CRLF-terminated, lines folded)
  wrapping the given VTIMEZONE and VEVENT components; nil when no event.
  Always METHOD:PUBLISH (read-only subscription feed): any iTIP METHOD
  from the source is dropped, but STATUS:CANCELLED inside an event is
  preserved."
  [cal-name vevents vtimezones]
  (when (seq vevents)
    (ical/serialize
     {:name       :vcalendar
      :properties [{:name :version :value "2.0"}
                   {:name :prodid :value "-//BONE//Event Export//EN"}
                   {:name :method :value "PUBLISH"}
                   {:name :x-wr-calname :value (str cal-name)}]
      :components (into (vec vtimezones) vevents)})))
