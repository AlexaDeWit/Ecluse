#!/usr/bin/env bash
# Deterministic unit test for aws-grants-check.sh, over a copy of the grants and the sources that
# build AWS requests. Run via `task test-scripts`.
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
mkdir -p "$work/tree/config" "$work/tree/app" "$work/tree/core/src"
cp "$here/../config/aws-grants.json" "$work/tree/config/"
cp -r "$here/../src" "$work/tree/"
mkdir "$work/tree/runtime"
cp -r "$here/../runtime/src" "$work/tree/runtime/"

fail=0
# $1 name, $2 expected exit, $3 expected text, then a command that changes the copied tree.
check() {
  local name="$1" want="$2" text="$3" rc=0
  shift 3
  rm -rf "$work/case"
  cp -r "$work/tree" "$work/case"
  cd "$work/case"
  "$@"
  bash "$here/aws-grants-check.sh" >"$work/out" 2>&1 || rc=$?
  if [ "$rc" != "$want" ] || ! grep -qF -- "$text" "$work/out"; then
    printf 'FAIL: %s: exit %s, wanted %s and "%s":\n' "$name" "$rc" "$want" "$text" >&2
    cat "$work/out" >&2
    fail=1
  fi
}
edit() {
  jq "$1" config/aws-grants.json >edited.json
  mv edited.json config/aws-grants.json
}
haskell() { printf '%s\n' "$@" >app/New.hs; }

check 'the repository passes' 0 'has a grant' true
check 'an import list' 1 'no role is granted sqs:PurgeQueue' \
  haskell 'import Amazonka.SQS qualified as Q (newPurgeQueue)' 'purge = Q.newPurgeQueue url'
check 'a request without a grant' 1 'no role is granted sqs:PurgeQueue' \
  haskell 'import Amazonka.SQS qualified as Q' 'purge = Q.newPurgeQueue url'
check 'a new service' 1 'no role is granted sns:Publish' \
  haskell 'import qualified Amazonka.SNS.Publish as SNS' 'tell = send (SNS.newPublish text)'
check 'a commented request' 0 'has a grant' \
  haskell 'import Amazonka.SQS qualified as Q' '-- Q.newPurgeQueue is not needed'
check 'another module under the same alias' 0 'has a grant' \
  haskell 'import Data.Queue qualified as Q' 'q = Q.newPurgeQueue'
check 'an import without an alias' 1 'import the service module qualified' \
  haskell 'import Amazonka.SQS (newPurgeQueue)'
check 'a dropped grant' 1 'no role is granted s3:PutObject, which the code needs for S3.PutObject' \
  edit 'del(.roles.pilot[] | select(.action == "s3:PutObject"))'
check 'the grant that a HEAD needs' 1 's3:GetObject, which the code needs for S3.HeadObject' \
  edit 'del(.roles[][] | select(.action == "s3:GetObject"))'
check 'a grant that nothing needs' 1 'sqs:PurgeQueue is granted, and no request in the code needs it' \
  edit '.roles.proxy += [{action: "sqs:PurgeQueue", resources: ["mirrorQueue"], purpose: "None"}]'
check 'a wildcard' 1 'not one named action' edit '.roles.proxy[0].action = "sqs:*"'
check 'an undefined resource' 1 'proxy, sqs:SendMessage: resource queue is not defined' \
  edit '.roles.proxy[0].resources = ["queue"]'
check 'an undefined case' 1 'when always is not defined' edit '.roles.proxy[0].when = "always"'
check 'a mistyped key' 1 'unknown key conditions' edit '.roles.proxy[0].conditions = {}'
check 'a repeated grant' 1 'proxy lists sqs:SendMessage twice' edit '.roles.proxy += [.roles.proxy[0]]'
check 'an unknown role' 1 'unknown role worker' edit '.roles.worker = []'

[ "$fail" -eq 0 ] && echo "aws-grants-check: all cases passed"
exit "$fail"
