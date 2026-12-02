(ns bone.test-helpers
  "Shared test utilities for Datalevin-backed tests."
  (:require [clojure.java.io :as io]
            [datalevin.core :as d]
            [bone.common :as common]
            [bone.lookup :as lookup])
  (:import [java.util Date]))

(defn setup-db!
  "Open a fresh, empty test database under a name no other test (or
  test process) can pick.  Returns {:conn :db-path} for `teardown!`."
  []
  (let [db-path (str (java.nio.file.Files/createTempDirectory
                      "bone-test-"
                      (make-array java.nio.file.attribute.FileAttribute 0)))]
    {:conn (d/get-conn db-path common/bone-schema) :db-path db-path}))

(defn teardown!
  "Close the Datalevin connection and delete the temporary database directory."
  [{:keys [conn db-path]}]
  (d/close conn)
  (let [dir (io/file db-path)]
    (when (.exists dir)
      (doseq [f (reverse (file-seq dir))]
        (.delete f)))))

(defmacro with-db
  "Run `body` with `conn` bound to a fresh, empty test database."
  [[conn] & body]
  `(let [ctx# (setup-db!)
         ~conn (:conn ctx#)]
     (try ~@body
          (finally (teardown! ctx#)))))

(defn insert-email!
  "Insert a bare email (no digest) and return its eid."
  [conn {:keys [mid from source date-sent subject]
         :or   {from "user@test.org" source "test"}}]
  (let [date (or date-sent (Date.))]
    (d/transact! conn [{:email/message-id      mid
                        :email/message-id-hash (common/mid-hash mid)
                        :email/subject         (or subject (str "Subject of " mid))
                        :email/from-address    from
                        :email/author-address  from
                        :email/source          source
                        :email/date-sent       date
                        :email/ingested-at     date}])
    (lookup/email-eid (d/db conn) mid)))

(defn insert-report!
  "Insert a report of `type` rooted at the email `email-eid` and return
  its eid.  Its last activity is `date-sent`, else the email's date."
  [conn {:keys [mid type email-eid date-sent]}]
  (let [email (d/pull (d/db conn) [:email/date-sent :email/author-address] email-eid)]
    (d/transact! conn [{:report/type                  type
                        :report/email                 email-eid
                        :report/message-id            mid
                        :report/message-id-hash       (common/mid-hash mid)
                        :report/last-activity         (or date-sent (:email/date-sent email))
                        :report/last-activity-address (:email/author-address email)}])
    (lookup/report-eid (d/db conn) mid)))
