(ns bone.ics-test
  "Unit tests for bone.ics: ICS detection, extraction, deduplication
  and VCALENDAR assembly."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.string :as str]
            [bone.ics :as ics]))

;; ---------------------------------------------------------------------------
;; ICS attachment detection
;; ---------------------------------------------------------------------------

(deftest ics-detection-test
  (testing "ics-file?: the .ics extension, case-insensitive, anywhere in a path"
    (is (true?  (ics/ics-file? "event.ics")))
    (is (true?  (ics/ics-file? "Meeting.ICS")))
    (is (true?  (ics/ics-file? "path/to/file.ics")))
    (is (false? (ics/ics-file? "readme.txt")))
    (is (false? (ics/ics-file? "ics-like.doc")))
    (is (false? (ics/ics-file? nil))))
  (testing "has-ics-attachment?: some attachment is an ics-file?"
    (is (ics/has-ics-attachment? [{:attachment/filename "readme.txt"}
                                  {:attachment/filename "meeting.ics"}]))
    (is (not (ics/has-ics-attachment? nil)))
    (is (not (ics/has-ics-attachment? []))))
  (testing "has-inline-ics?: a VCALENDAR holding a VEVENT"
    (is (ics/has-inline-ics?
         "Some text\nBEGIN:VCALENDAR\nVERSION:2.0\nBEGIN:VEVENT\nSUMMARY:Test\nEND:VEVENT\nEND:VCALENDAR"))
    (is (ics/has-inline-ics? "begin:vcalendar\nbegin:vevent\nend:vevent\nend:vcalendar"))
    (is (not (ics/has-inline-ics? "BEGIN:VCALENDAR\nVERSION:2.0\nEND:VCALENDAR")))
    (is (not (ics/has-inline-ics? "Hello world")))
    (is (not (ics/has-inline-ics? nil)))))

;; ---------------------------------------------------------------------------
;; ICS parsing and assembly
;; ---------------------------------------------------------------------------

(defn- component
  "The single component named k that the lines make."
  [k & lines]
  (let [text (str/join "\r\n" lines)]
    (first (if (= :vtimezone k) (ics/extract-vtimezones text) (ics/extract-vevents text)))))

(defn- vevent [& lines]
  (apply component :vevent (concat ["BEGIN:VEVENT"] lines ["END:VEVENT"])))

(defn- vtimezone [& lines]
  (apply component :vtimezone (concat ["BEGIN:VTIMEZONE"] lines ["END:VTIMEZONE"])))

(deftest normalize-ics-eol-test
  (testing "lone LF becomes CRLF"
    (is (= "a\r\nb\r\n" (ics/normalize-ics-eol "a\nb\n"))))
  (testing "existing CRLF is preserved (not doubled)"
    (is (= "a\r\nb" (ics/normalize-ics-eol "a\r\nb"))))
  (testing "lone CR becomes CRLF"
    (is (= "a\r\nb" (ics/normalize-ics-eol "a\rb"))))
  (testing "nil-safe"
    (is (nil? (ics/normalize-ics-eol nil)))))

(deftest extract-vevents-test
  (testing "extracts a single VEVENT, whatever its line endings"
    (is (= [{:name :vevent :properties [{:name :uid :value "a@x"}]}]
           (ics/extract-vevents "BEGIN:VEVENT\nUID:a@x\nEND:VEVENT"))))
  (testing "extracts multiple adjacent VEVENTs without merging them"
    (is (= ["a" "b"]
           (map #(ics/ics-property % :uid)
                (ics/extract-vevents (str "BEGIN:VEVENT\nUID:a\nEND:VEVENT\n"
                                          "BEGIN:VEVENT\nUID:b\nEND:VEVENT\n"))))))
  (testing "extracts the VEVENTs of every VCALENDAR, in order"
    (is (= ["a" "b" "c"]
           (map #(ics/ics-property % :uid)
                (ics/extract-vevents
                 (str "BEGIN:VCALENDAR\nBEGIN:VEVENT\nUID:a\nEND:VEVENT\n"
                      "BEGIN:VEVENT\nUID:b\nEND:VEVENT\nEND:VCALENDAR\n"
                      "BEGIN:VCALENDAR\nBEGIN:VEVENT\nUID:c\nEND:VEVENT\nEND:VCALENDAR\n"))))))
  (testing "a calendar inside a mail body: the text around it is skipped"
    (is (= ["Réunion, salle 2"]
           (map #(ics/ics-property % :summary)
                (ics/extract-vevents
                 (str "Hello,\n\nHere is the invitation:\n\n"
                      "BEGIN:VCALENDAR\nVERSION:2.0\nBEGIN:VEVENT\nUID:a@x\n"
                      "SUMMARY:Réunion\\, sal\n le 2\nEND:VEVENT\nEND:VCALENDAR\n\n-- \nSignature\n"))))))
  (testing "names are case-insensitive"
    (is (= 1 (count (ics/extract-vevents "begin:vcalendar\nbegin:vevent\nuid:a\nend:vevent\nend:vcalendar")))))
  (testing "a calendar quoted in a reply is not one"
    (is (nil? (ics/extract-vevents
               "> BEGIN:VCALENDAR\n> BEGIN:VEVENT\n> UID:a\n> END:VEVENT\n> END:VCALENDAR\n"))))
  (testing "an event that the mail cuts short is still read"
    (is (= ["a"] (map #(ics/ics-property % :uid)
                      (ics/extract-vevents "BEGIN:VCALENDAR\nBEGIN:VEVENT\nUID:a\n")))))
  (testing "no VEVENT yields nil"
    (is (nil? (ics/extract-vevents "BEGIN:VCALENDAR\nEND:VCALENDAR")))
    (is (nil? (ics/extract-vevents "Hello world")))
    (is (nil? (ics/extract-vevents "Write BEGIN:VEVENT, then the properties.")))
    (is (nil? (ics/extract-vevents nil)))))

(deftest extract-vtimezones-test
  (is (= ["Europe/Paris"]
         (map #(ics/ics-property % :tzid)
              (ics/extract-vtimezones
               (str "BEGIN:VCALENDAR\nBEGIN:VTIMEZONE\nTZID:Europe/Paris\n"
                    "BEGIN:STANDARD\nDTSTART:19701025T030000\nEND:STANDARD\n"
                    "END:VTIMEZONE\nBEGIN:VEVENT\nUID:a\nEND:VEVENT\nEND:VCALENDAR\n")))))
  (is (nil? (ics/extract-vtimezones "BEGIN:VEVENT\nUID:a\nEND:VEVENT"))))

(deftest ics-property-test
  (testing "reads a property value, trimmed"
    (is (= "a@x" (ics/ics-property (vevent "UID: a@x ") :uid))))
  (testing "a number is a number"
    (is (= 5 (ics/ics-property (vevent "SEQUENCE:5") :sequence))))
  (testing "the property is the component's own, not that of an alarm inside it"
    (is (= "event-1"
           (ics/ics-property (vevent "BEGIN:VALARM" "UID:alarm-1" "ACTION:DISPLAY"
                                     "TRIGGER:-PT15M" "END:VALARM"
                                     "UID:event-1")
                             :uid))))
  (testing "absent property yields nil"
    (is (nil? (ics/ics-property (vevent "UID:a") :summary)))))

(deftest dedupe-vevents-test
  (let [v0 (vevent "UID:a@x" "SEQUENCE:0" "SUMMARY:old")
        v1 (vevent "UID:a@x" "SEQUENCE:1" "SUMMARY:new")
        vb (vevent "UID:b@x")]
    (testing "same UID collapses to the highest SEQUENCE"
      (is (= [v1] (ics/dedupe-vevents [v0 v1]))))
    (testing "among equal SEQUENCEs the first seen is kept"
      (is (= [v1] (ics/dedupe-vevents [v1 (vevent "UID:a@x" "SEQUENCE:1" "SUMMARY:other")]))))
    (testing "an unparseable SEQUENCE counts as 0"
      (is (= [v1] (ics/dedupe-vevents [(vevent "UID:a@x" "SEQUENCE:abc") v1]))))
    (testing "result keeps first-seen UID order"
      (is (= [v1 vb] (ics/dedupe-vevents [v0 vb v1]))))
    (testing "distinct UID-less events are all kept"
      (let [n1 (vevent "SUMMARY:x")
            n2 (vevent "SUMMARY:y")]
        (is (= [n1 n2] (ics/dedupe-vevents [n1 n2])))))
    (testing "identical UID-less events collapse to a single first-seen copy"
      (let [n1 (vevent "SUMMARY:x")
            n2 (vevent "SUMMARY:y")]
        (is (= [n1] (ics/dedupe-vevents [n1 n1])))
        (is (= [n1 n2] (ics/dedupe-vevents [n1 n2 n1])))))
    (testing "events that differ only by the UID of an alarm are one event"
      (let [a1 (vevent "UID:a@x" "BEGIN:VALARM" "UID:alarm-1" "END:VALARM")
            a2 (vevent "UID:a@x" "BEGIN:VALARM" "UID:alarm-2" "END:VALARM")]
        (is (= [a1] (ics/dedupe-vevents [a1 a2])))))

    ;; Recurring event: the master and a per-occurrence override share the
    ;; same UID but differ by RECURRENCE-ID -- both must survive.
    (let [master (vevent "UID:r@x" "DTSTART:20260601T100000Z" "RRULE:FREQ=WEEKLY")
          occ    (vevent "UID:r@x" "RECURRENCE-ID:20260608T100000Z" "SEQUENCE:0"
                         "DTSTART:20260608T150000Z")
          occ-v1 (vevent "UID:r@x" "RECURRENCE-ID:20260608T100000Z" "SEQUENCE:1"
                         "DTSTART:20260608T160000Z")]
      (testing "master and per-occurrence override (same UID, distinct RECURRENCE-ID) are both kept"
        (is (= [master occ] (ics/dedupe-vevents [master occ]))))
      (testing "two updates of the same occurrence collapse to the highest SEQUENCE"
        (is (= [occ-v1] (ics/dedupe-vevents [occ occ-v1]))))
      (testing "master is independent of its occurrence overrides"
        (is (= [master occ-v1] (ics/dedupe-vevents [master occ occ-v1])))))))

(deftest dedupe-vtimezones-test
  (let [paris  (vtimezone "TZID:Europe/Paris")
        paris2 (vtimezone "TZID:Europe/Paris" "X-NOTE:dup")
        utc    (vtimezone "TZID:UTC")
        anon   (vtimezone)]
    (testing "one VTIMEZONE per TZID, first-seen"
      (is (= [paris utc] (ics/dedupe-vtimezones [paris paris2 utc]))))
    (testing "anonymous (TZID-less) VTIMEZONE is dropped"
      (is (= [paris] (ics/dedupe-vtimezones [anon paris]))))))

(defn- octets [^String s] (alength (.getBytes s "UTF-8")))

(deftest build-vcalendar-test
  (let [event (vevent "UID:a@x")
        vtz   (vtimezone "TZID:Europe/Paris")]
    (testing "nil when there is no event"
      (is (nil? (ics/build-vcalendar "src events" [] [vtz]))))
    (testing "wraps VTIMEZONE before VEVENT inside one VCALENDAR"
      (is (= (str "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//BONE//Event Export//EN\r\n"
                  "METHOD:PUBLISH\r\nX-WR-CALNAME:src events\r\n"
                  "BEGIN:VTIMEZONE\r\nTZID:Europe/Paris\r\nEND:VTIMEZONE\r\n"
                  "BEGIN:VEVENT\r\nUID:a@x\r\nEND:VEVENT\r\n"
                  "END:VCALENDAR\r\n")
             (ics/build-vcalendar "src events" [event] [vtz]))))
    (testing "the calendar name is escaped as text"
      (is (str/includes? (ics/build-vcalendar "v1.0, final; back\\slash\nl2" [event] [])
                         "X-WR-CALNAME:v1.0\\, final\\; back\\\\slash\\nl2\r\n")))
    (testing "long lines are folded to 75 octets, never inside a character"
      (let [emoji (String. (Character/toChars 0x1F600)) ; non-BMP, 4 UTF-8 octets
            name  (str (apply str (repeat 120 "x")) (apply str (repeat 40 "é"))
                       (apply str (repeat 30 emoji)))
            doc   (ics/build-vcalendar name [event] [])]
        (is (every? #(<= (octets %) 75) (str/split doc #"\r\n")))
        (is (str/includes? (str/replace doc "\r\n " "") (str "X-WR-CALNAME:" name "\r\n")))))
    (testing "what an event holds is written back: parameters, escapes, nested components"
      (let [lines ["BEGIN:VEVENT" "UID:a@x" "DTSTART;TZID=Europe/Paris:20260101T100000"
                   "SUMMARY:Réunion\\, salle 2" "STATUS:CANCELLED"
                   "ATTENDEE;CN=\"Doe, Jane\";ROLE=CHAIR:mailto:jane@example.org"
                   "X-UNKNOWN;X-P=1:kept as it is"
                   "BEGIN:VALARM" "ACTION:DISPLAY" "TRIGGER:-PT15M" "DESCRIPTION:x" "END:VALARM"
                   "END:VEVENT"]
            doc   (ics/build-vcalendar "c" (ics/extract-vevents (str/join "\n" lines)) [])]
        (is (str/includes? doc (str (str/join "\r\n" lines) "\r\n")))))))
