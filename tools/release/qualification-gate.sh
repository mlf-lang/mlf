#!/usr/bin/env bash
# Missing, skipped, cancelled, pending and failed prerequisites all fail closed.
set -euo pipefail
printf '%s\n' "${CHECKS:?qualification results required}" | jq -e '
  (keys | sort) == (["metadata","mac-bootstrap-manager","mac-bootstrap-root","mac-prerequisites","linux-candidate","linux-arm64-candidate","mac-port-preparation","mac-port-preparation-tail","mac-port","mac-unit","mac-tests","linux-port-preparation","linux-port","linux-tests","windows","benchmark-game"] | sort) and
  all(.[]; .result == "success")'
