;; Copyright (c) 2026 Bastien Guerry <bzg@gnu.org>
;; SPDX-License-Identifier: EPL-2.0
;; License-Filename: LICENSES/EPL-2.0.txt

(ns bone.tracking
  "Database-level timestamps read by the bb scripts.
  Separated from bone.common so that common stays datalevin-free."
  (:require [datalevin.core :as d])
  (:import [java.util Date]))

(def ^:const meta-ident "global")

(defn mark-modified!
  "Stamp :meta/last-modified with now: bb export skips its run when
  the database was not modified since the previous one.  Called once
  per digested email and once per expiry pass, not per change."
  [conn]
  (d/transact! conn [{:meta/ident meta-ident :meta/last-modified (Date.)}]))

(defn ensure-created-at!
  "Stamp :meta/created-at once, the first time the database is opened:
  its birth.  bb notify mails no command failure whose email predates
  it, so a --fresh replay stays silent."
  [conn]
  (let [db (d/db conn)]
    (when-not (some->> (d/entid db [:meta/ident meta-ident])
                       (d/pull db [:meta/created-at])
                       :meta/created-at)
      (d/transact! conn [{:meta/ident meta-ident :meta/created-at (Date.)}]))))
