#!/bin/bash
config_file=$1
override_file=$2
cron_file=/etc/cron.d/pubsub-handler

job() {
  local schedule=$1
  local script=$2
  echo "$schedule root /usr/local/bin/node /app/utilities/node/$script.mjs $config_file $override_file > /proc/1/fd/1 2> /proc/1/fd/2"
}

{
  job "*/5 * * * *" reconcile-query-state
  job "17 3 * * *" purge-unowned-queries
  job "57 3 * * *" expire-queries
} > "$cron_file"
