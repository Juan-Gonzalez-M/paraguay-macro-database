#!/usr/bin/env bash
# Usage: ./update_database.sh --scope=<scope_id> [--expected-schema=<integer>]
# Arguments are passed through to run_update.R; see its header for the options.
set -euo pipefail
cd "$(dirname "$0")"
Rscript --vanilla run_update.R "$@"
