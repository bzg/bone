;; Copyright (c) 2026 Bastien Guerry <bzg@gnu.org>
;; SPDX-License-Identifier: EPL-2.0
;; License-Filename: LICENSES/EPL-2.0.txt

(ns bone.logging
  "Daemon file logging: size parsing, rotation, Timbre file appender,
  exception-msg."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [taoensso.timbre :as log]))

(defn exception-msg
  "(.getMessage e) or the exception class name (avoids nil-rendered logs)."
  [^Throwable e]
  (or (.getMessage e) (str (class e))))

(defn parse-size
  "\"10MB\" => bytes (supports KB/MB/GB, internal spaces tolerated).
  Returns nil on bad input."
  [s]
  (let [s (str/replace (str/upper-case (str s)) #"\s+" "")]
    (cond
      (str/ends-with? s "GB") (some-> (parse-long (str/replace s #"GB$" "")) (* 1024 1024 1024))
      (str/ends-with? s "MB") (some-> (parse-long (str/replace s #"MB$" "")) (* 1024 1024))
      (str/ends-with? s "KB") (some-> (parse-long (str/replace s #"KB$" "")) (* 1024))
      :else                   (parse-long s))))

(defn rotate-log!
  "Rotate log-file if it exceeds max-bytes, keeping up to backlog files."
  [log-file max-bytes backlog]
  (let [f (io/file log-file)]
    (when (and (.exists f) (> (.length f) max-bytes))
      (doseq [i (range (dec backlog) 0 -1)]
        (let [src (io/file (str log-file "." i))
              dst (io/file (str log-file "." (inc i)))]
          (when (.exists src) (.renameTo src dst))))
      (.renameTo f (io/file (str log-file ".1"))))))

(def ^:private file-log-lock (Object.))

(defn- escape-log-line
  "Neutralize CR/LF in a single log message so email-controlled fields
  (subject, From, ...) cannot inject forged log lines."
  ^String [^String s]
  (-> s
      (str/replace "\r" "\\r")
      (str/replace "\n" "\\n")))

(defn configure-file-logging!
  "Attach a Timbre file appender when `:file` is set."
  [{:keys [file level max-size backlog]
    :or   {level :warn max-size "10MB" backlog 5}}]
  (when file
    (io/make-parents file)
    (let [max-bytes (or (parse-size max-size)
                        ;; nil would NPE in rotate-log! on every append.
                        (do (log/warn "Invalid :max-size" (pr-str max-size)
                                      "-- falling back to 10MB")
                            (parse-size "10MB")))]
      (log/merge-config!
       {:appenders
        {:file
         {:enabled?  true
          :min-level level
          :fn        (fn [data]
                       (locking file-log-lock
                         (rotate-log! file max-bytes backlog)
                         (let [^Throwable err (:?err data)
                               trace (when err
                                       (with-out-str
                                         (.printStackTrace err
                                                           (java.io.PrintWriter. *out*))))]
                           (spit file
                                 (str (force (:timestamp_ data)) " "
                                      (str/upper-case (name (:level data))) " "
                                      (:?ns-str data) " - "
                                      (escape-log-line (force (:msg_ data))) "\n"
                                      trace)
                                 :append true))))}}}))))
