#!/usr/bin/env bash
# Offline regression checks: no Google/AWS access or real credentials required.
set -euo pipefail

source "${BASH_SOURCE%/*}/../bigquery.sh"

export HASURA_BIGQUERY_TEST_DIR=test-folder
export HASURA_BIGQUERY_BILLING_ACCT=test-billing-account
export HASURA_BIGQUERY_IAM_ACCOUNT=test-service-account@example.invalid
unset HASURA_BIGQUERY_API_KEY
verify_temp_project_env

for required in HASURA_BIGQUERY_TEST_DIR HASURA_BIGQUERY_BILLING_ACCT HASURA_BIGQUERY_IAM_ACCOUNT; do
  if (unset "$required"; verify_temp_project_env) >/dev/null 2>&1; then
    echo "missing $required was unexpectedly accepted" >&2
    exit 1
  fi
done

gcloud() {
  [[ "$*" == "auth print-access-token test-service-account@example.invalid --project=test-project" ]] || return 90
  printf '%s' offline-test-token
}

attempts=0
curl() {
  local expected='https://content-bigquery.googleapis.com/bigquery/v2/projects/test-project/datasets/test-dataset/tables?alt=json'
  if [[ "$#" -ne 6 || "$1" != --fail || "$2" != --output || "$3" != /dev/null || "$4" != "$expected" || "$5" != -H || "$6" != 'Authorization: Bearer offline-test-token' ]]; then
    echo 'unexpected readiness request arguments' >&2
    exit 1
  fi
  attempts=$((attempts + 1))
  [[ "$attempts" -ge 3 ]]
}
sleep() { :; }

ensure_bigquery_dataset test-project test-dataset
[[ "$attempts" -eq 3 ]]

# A stale inherited API key must not affect the request either.
export HASURA_BIGQUERY_API_KEY=deliberately-invalid-offline-value
attempts=0
ensure_bigquery_dataset test-project test-dataset
[[ "$attempts" -eq 3 ]]

echo 'BigQuery OAuth-only readiness regression checks passed'
