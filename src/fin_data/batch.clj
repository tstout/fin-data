(ns fin-data.batch
  (:require [fin-data.db-io :refer [purge-logs]]
            [fin-data.backup :refer [backup-daily!]]
            [fin-data.summary :refer [send-daily-summary!]]
            [clojure.tools.logging :as log]
            [fin-data.boa-parse :as boa]
            [fin-data.timers :refer [daily-fn]]))
           
(def log-cleaner
  (delay (daily-fn "America/Chicago" 19 00 purge-logs)
         (log/info "Log cleaner started - every day at 19:00 CST")))

(def email-poller
  (delay (boa/poller 5)
         (log/info "Email poller started - 5 minute interval")))

(def database-backup
  (delay (daily-fn "America/Chicago" 02 00 backup-daily!)
         (log/info "Daily database backup started - every day at 02:00 America/Chicago")))

(def daily-summary
  (delay (daily-fn "America/Chicago" 06 00 send-daily-summary!)
         (log/info "Daily email summary started - every day at 06:00 America/Chicago")))

(defn start-batch-jobs []
  @log-cleaner 
  @email-poller 
  @database-backup
  @daily-summary
  (log/info "Batch jobs started"))


(comment
  ;;
  )