#!/usr/bin/env bash
job=main
for argument; do
  case "$argument" in
    --jobname=*) job="${argument#--jobname=}" ;;
  esac
done
message='! lisptex: the engine is not implemented yet.'
echo "$message"
echo "$message" > "$job.log"
exit 1
