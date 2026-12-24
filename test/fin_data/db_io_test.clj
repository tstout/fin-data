(ns fin-data.db-io-test
  (:require [clojure.test :refer [deftest is]]
            [fin-data.db-io :refer [to-sql-date]])
  (:import [java.util Locale]))

(deftest parses-email-dates-with-single-or-double-digit-days
  (is (= (java.sql.Date/valueOf "2026-12-23")
         (to-sql-date "December 23, 2026")))
  (is (= (java.sql.Date/valueOf "2024-04-09")
         (to-sql-date "April 09, 2024"))))

(deftest parses-abbreviated-and-numeric-us-email-dates
  (is (= (java.sql.Date/valueOf "2026-12-23")
         (to-sql-date "Dec 23, 2026")))
  (is (= (java.sql.Date/valueOf "2026-12-03")
         (to-sql-date "12/3/2026")))
  (is (= (java.sql.Date/valueOf "2026-12-23")
         (to-sql-date "12/23/2026"))))

(deftest parses-email-dates-independent-of-default-locale
  (let [default-locale (Locale/getDefault)]
    (try
      (Locale/setDefault Locale/FRANCE)
      (is (= (java.sql.Date/valueOf "2026-12-23")
             (to-sql-date "December 23, 2026")))
      (finally
        (Locale/setDefault default-locale)))))

(deftest falls-back-to-epoch-date-for-unrecognized-email-date
  (is (= (java.sql.Date/valueOf "1970-01-01")
         (to-sql-date "not a date")))
  (is (= (java.sql.Date/valueOf "1970-01-01")
         (to-sql-date nil))))
