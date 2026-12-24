(ns fin-data.summary-test
  (:require [clojure.string :as string]
            [clojure.test :refer [deftest is]]
            [fin-data.db-io :as db]
            [fin-data.summary :refer [send-daily-summary! summary-email-body]]
            [next.jdbc :as jdbc])
  (:import [java.sql Date Timestamp]
           [java.time LocalDate LocalDateTime]
           [java.util UUID]
           [org.h2.jdbcx JdbcDataSource]))

(defn- summary-test-datasource []
  (doto (JdbcDataSource.)
    (.setURL (str "jdbc:h2:mem:summary-test-" (UUID/randomUUID) ";DB_CLOSE_DELAY=-1"))
    (.setUser "sa")
    (.setPassword "")))

(defn- create-summary-schema! [datasource]
  (with-open [conn (jdbc/get-connection datasource)]
    (jdbc/execute! conn ["CREATE SCHEMA FINKRATZEN"])
    (jdbc/execute! conn ["CREATE SCHEMA SYS_LOADER"])
    (jdbc/execute! conn
                   [(str "CREATE TABLE FINKRATZEN.CHECKING ("
                         "ID VARCHAR(100) PRIMARY KEY, POSTING_DATE DATE NOT NULL, "
                         "AMOUNT DECIMAL(19, 4), MERCHANT VARCHAR(200), RECORD_CREATED TIMESTAMP)")])
    (jdbc/execute! conn
                   [(str "CREATE TABLE SYS_LOADER.EVENT_LOGS ("
                         "ID VARCHAR(50) PRIMARY KEY, DATE_TIME TIMESTAMP, APP_NAME VARCHAR(255), "
                         "THREAD_NAME VARCHAR(255), CLASS VARCHAR(100), LEVEL VARCHAR(10), "
                         "MESSAGE VARCHAR(4000), EXCEPTION VARCHAR(4000))")]))
  datasource)

(deftest recent-summary-queries-limit-and-filter-results
  (let [datasource (create-summary-schema! (summary-test-datasource))]
    (with-open [conn (jdbc/get-connection datasource)]
      (doseq [day (range 1 13)]
        (jdbc/execute! conn
                       [(str "INSERT INTO FINKRATZEN.CHECKING "
                             "(ID, POSTING_DATE, AMOUNT, MERCHANT, RECORD_CREATED) "
                             "VALUES (?, ?, ?, ?, ?)")
                        (str "txn-" day)
                        (Date/valueOf (LocalDate/of 2026 12 day))
                        (bigdec day)
                        (str "merchant-" day)
                        (Timestamp/valueOf (LocalDateTime/of 2026 12 day 12 0))])
        (jdbc/execute! conn
                       [(str "INSERT INTO SYS_LOADER.EVENT_LOGS "
                             "(ID, DATE_TIME, APP_NAME, LEVEL, CLASS, MESSAGE) "
                             "VALUES (?, ?, ?, ?, ?, ?)")
                        (str "warn-" day)
                        (Timestamp/valueOf (LocalDateTime/of 2026 12 day 12 0))
                        "fin-data"
                        "WARN"
                        "test"
                        (str "warning-" day)]))
      (jdbc/execute! conn
                     [(str "INSERT INTO SYS_LOADER.EVENT_LOGS "
                           "(ID, DATE_TIME, APP_NAME, LEVEL, CLASS, MESSAGE) "
                           "VALUES (?, ?, ?, ?, ?, ?)")
                      "info-latest"
                      (Timestamp/valueOf (LocalDateTime/of 2026 12 31 12 0))
                      "fin-data"
                      "INFO"
                      "test"
                      "ignore-info"])
      (jdbc/execute! conn
                     [(str "INSERT INTO SYS_LOADER.EVENT_LOGS "
                           "(ID, DATE_TIME, APP_NAME, LEVEL, CLASS, MESSAGE) "
                           "VALUES (?, ?, ?, ?, ?, ?)")
                      "other-app"
                      (Timestamp/valueOf (LocalDateTime/of 2026 12 31 12 1))
                      "another-app"
                      "ERROR"
                      "test"
                      "ignore-other-app"]))
    (with-redefs [db/data-src (constantly datasource)]
      (let [transactions (db/select-recent-checking)
            logs (db/select-recent-non-info-logs)]
        (is (= 10 (count transactions)))
        (is (= "merchant-12" (:merchant (first transactions))))
        (is (= "merchant-3" (:merchant (last transactions))))
        (is (= 10 (count logs)))
        (is (= "warning-12" (:message (first logs))))
        (is (= "warning-3" (:message (last logs))))
        (is (every? #(= "WARN" (:level %)) logs))))))

(deftest summary-email-body-includes-both-report-sections
  (let [body (summary-email-body
              [{:posting_date (Date/valueOf "2026-12-23")
                :amount (bigdec "-12.34")
                :merchant "Example Merchant"}]
              [{:date_time (Timestamp/valueOf "2026-12-23 12:00:00")
                :level "ERROR"
                :class "fin-data.test"
                :message "Example failure"
                :exception nil}])]
    (is (string/includes? body "Last 10 checking transactions"))
    (is (string/includes? body "Example Merchant"))
    (is (string/includes? body "Last 10 logs other than INFO"))
    (is (string/includes? body "Example failure"))))

(deftest summary-email-body-handles-empty-sections
  (let [body (summary-email-body [] [])]
    (is (string/includes? body "Last 10 checking transactions:\nNone"))
    (is (string/includes? body "Last 10 logs other than INFO:\nNone"))))

(deftest send-daily-summary-reports-smtp-failures
  (with-redefs [fin-data.creds/fetch-account (fn [_] {:user "inbox@example.com"
                                                       :pass "test"})
                db/select-recent-checking (constantly [])
                db/select-recent-non-info-logs (constantly [])
                postal.core/send-message (fn [& _] {:code 99
                                                    :error Exception
                                                    :message "SMTP unavailable"})]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"Daily summary email was not sent"
                          (send-daily-summary!)))))

(deftest send-daily-summary-to-the-polled-inbox
  (let [sent-message (atom nil)
        inbox "inbox@example.com"]
    (with-redefs [fin-data.creds/fetch-account (fn [_] {:user inbox :pass "test"})
                  db/select-recent-checking (constantly [])
                  db/select-recent-non-info-logs (constantly [])
                  postal.core/send-message (fn [server message]
                                             (reset! sent-message [server message])
                                             {:code 0})]
      (send-daily-summary!))
    (let [[server message] @sent-message]
      (is (= "smtp.gmail.com" (:host server)))
      (is (= true (:ssl server)))
      (is (= inbox (:from message)))
      (is (= inbox (:to message)))
      (is (= "fin-data daily summary" (:subject message))))))
