(ns fin-data.summary
  (:require [clojure.pprint :refer [print-table]]
            [clojure.tools.logging :as log]
            [fin-data.creds :refer [fetch-account]]
            [fin-data.db-io :as db]
            [postal.core :refer [send-message]])
  (:import [java.time LocalDate ZoneId]))

(def ^:private gmail-account-url
  "http://localhost:8080/v1/config/account/gmail-tstout")

(defn- table-text [rows]
  (if (seq rows)
    (with-out-str (print-table rows))
    "None\n"))

(defn summary-email-body [transactions logs]
  (str "Fin-data daily summary - "
       (LocalDate/now (ZoneId/of "America/Chicago"))
       "\n\nLast 10 checking transactions:\n"
       (table-text transactions)
       "\nLast 10 logs other than INFO:\n"
       (table-text logs)))

(defn send-daily-summary! []
  (log/info "Sending daily summary email...")
  (let [{:keys [user pass]} (fetch-account gmail-account-url)
        transactions (db/select-recent-checking)
        logs (db/select-recent-non-info-logs)
        body (summary-email-body transactions logs)
        response (send-message {:host "smtp.gmail.com"
                                :user user
                                :pass pass
                                :ssl true}
                               {:from user
                                :to user
                                :subject "fin-data daily summary"
                                :body body})]
    (when-not (and (map? response)
                   (= 0 (:code response)))
      (throw (ex-info "Daily summary email was not sent"
                      (select-keys response [:code :error :message]))))
    (log/info "Daily summary email sent")))
