(ns fin-data.backup-test
  (:require [clojure.test :refer [deftest is]]
            [fin-data.backup :refer [prune-local-backups!]])
  (:import [java.nio.file Files]))

(deftest prune-local-backups-keeps-newest-generated-backup
  (let [directory (Files/createTempDirectory
                   "fin-data-backup-test"
                   (make-array java.nio.file.attribute.FileAttribute 0))
        older (.resolve directory "fin-data-20261220-010000-000.zip")
        newest (.resolve directory "fin-data-20261220-020000-000.zip")
        unrelated (.resolve directory "notes.zip")]
    (try
      (doseq [path [older newest unrelated]]
        (spit (.toFile path) "backup"))
      (prune-local-backups! (.toFile directory))
      (is (not (Files/exists older (make-array java.nio.file.LinkOption 0))))
      (is (Files/exists newest (make-array java.nio.file.LinkOption 0)))
      (is (Files/exists unrelated (make-array java.nio.file.LinkOption 0)))
      (finally
        (doseq [path [older newest unrelated directory]]
          (Files/deleteIfExists path))))))
