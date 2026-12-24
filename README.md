# fin-data

This is a storage facility for a bespoke banking situation.

## Database backups

The service creates a daily H2 backup at 02:00 America/Chicago time. Backups
are written to `~/.fin-data/backups`, keeping the newest successful archive.

The host is fetched for each backup from the local config-service account
`http://localhost:8080/v1/config/account/ssh-backup`. The upload destination is
`/home/opc/backup/fin-kratzen`. After verifying an upload, the service keeps
only the newest generated fin-data backup there. A failed backup, config
lookup, or upload does not trigger rotation, preserving the previous backup.

## Daily email summary

Sent containing a few items of interest to me.

