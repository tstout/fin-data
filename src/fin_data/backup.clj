(ns fin-data.backup
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as string]
            [clojure.tools.logging :as log]
            [next.jdbc :as jdbc]
            [fin-data.creds :refer [fetch-account-user-id]]
            [fin-data.db-io :refer [data-src]])
  (:import [java.nio.file Files]
           [java.nio.file.attribute PosixFilePermissions]
           [java.time LocalDateTime]
           [java.time.format DateTimeFormatter]))

(def ^:private backup-name-pattern
  #"^fin-data-\d{8}-\d{6}-\d{3}\.zip$")

(def ^:private backup-name-format
  (DateTimeFormatter/ofPattern "yyyyMMdd-HHmmss-SSS"))

(def ^:private remote-backup-directory
  "/home/opc/backup/fin-kratzen")

(def ^:private backup-account-url
  "http://localhost:8080/v1/config/account/ssh-backup")

(def ^:private private-directory-permissions
  (PosixFilePermissions/fromString "rwx------"))

(def ^:private private-file-permissions
  (PosixFilePermissions/fromString "rw-------"))

(defn backup-directory []
  (io/file (System/getProperty "user.home") ".fin-data" "backups"))

(defn- ensure-private-backup-directory! [^java.io.File directory]
  (let [path (.toPath directory)]
    (Files/createDirectories path
                             (into-array
                              java.nio.file.attribute.FileAttribute
                              [(PosixFilePermissions/asFileAttribute
                                private-directory-permissions)]))
    (Files/setPosixFilePermissions path private-directory-permissions)))

(defn- next-backup-file []
  (io/file (backup-directory)
           (str "fin-data-"
                (.format (LocalDateTime/now) backup-name-format)
                ".zip")))

(defn- create-local-backup! []
  (let [^java.io.File archive (next-backup-file)
        path (.getAbsolutePath archive)
        sql-path (string/replace path "'" "''")]
    (ensure-private-backup-directory! (backup-directory))
    (with-open [conn (jdbc/get-connection (data-src))]
      (jdbc/execute! conn [(str "BACKUP TO '" sql-path "'")]))
    (Files/setPosixFilePermissions (.toPath archive) private-file-permissions)
    archive))

(defn- backups-in [^java.io.File directory]
  (->> (.listFiles directory)
       (filter #(and (.isFile %)
                     (re-matches backup-name-pattern (.getName %))))
       (sort-by #(.getName %) #(compare %2 %1))))

(defn prune-local-backups!
  "Keep the newest local backup and remove older generated backup archives."
  [directory]
  (doseq [^java.io.File archive (rest (backups-in directory))]
    (Files/delete (.toPath archive))))

(defn- run-command! [args]
  (let [{:keys [exit err out]} (apply shell/sh args)]
    (when-not (zero? exit)
      (throw (ex-info (str "Backup command failed: " (first args))
                      {:command (first args)
                       :exit exit
                       :stderr err
                       :stdout out})))
    out))

(defn- ssh! [host command]
  (run-command! ["ssh"
                 "-o" "BatchMode=yes"
                 "-o" "ConnectTimeout=15"
                 host
                 command]))

(defn- upload-backup! [host ^java.io.File archive]
  (let [file-name (.getName archive)
        remote-file (str remote-backup-directory "/" file-name)]
    (run-command! ["scp"
                   "-q"
                   "-o" "BatchMode=yes"
                   "-o" "ConnectTimeout=15"
                   (.getAbsolutePath archive)
                   (str host ":" remote-file)])
    (ssh! host (str "chmod 600 '" remote-file "' && test -s '" remote-file "'"))
    (ssh! host
          (str "find '" remote-backup-directory
               "' -maxdepth 1 -type f -name 'fin-data-*.zip' -printf '%f\\n'"
               " | sort -r | tail -n +2"
               " | xargs -r -I '{}' rm -- '"
               remote-backup-directory "/{}'"))))

(defn- configured-backup-host []
  (let [host (some-> (fetch-account-user-id backup-account-url)
                     string/trim
                     not-empty)]
    (or host
        (throw (ex-info "Config-service returned an empty SSH backup destination"
                        {:uri backup-account-url})))))

(defn backup-daily! []
  (let [archive (create-local-backup!)
        host (configured-backup-host)]
    (log/infof "Uploading database backup to %s" host)
    (upload-backup! host archive)
    (prune-local-backups! (backup-directory))
    (log/infof "Database backup complete: %s" (.getAbsolutePath archive))
    archive))
    
(comment
  (backup-directory)
  (backup-daily!)
  (ns-publics 'fin-data.backup)
 ;;
 )