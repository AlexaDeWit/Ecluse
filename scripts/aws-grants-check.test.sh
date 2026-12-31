#!/usr/bin/env bash
# Deterministic unit test for aws-grants-check.sh, over a small grants file and one source file.
# Run via `task test-scripts`.
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
mkdir -p "$work"/tree/{config,app,src,core/src,runtime/src}
cat >"$work/tree/runtime/src/Store.hs" <<'EOF'
import Amazonka qualified as AWS
import Amazonka.CodeArtifact qualified as CA
import Amazonka.S3 qualified as S3
import Amazonka.S3.Lens qualified as S3L
import Amazonka.Types qualified as Types

observe = AWS.sendEither env (Capped (S3.newHeadObject bucket key))
list = S3.newListObjectsV2 bucket & S3L.prefix ?~ key
mark = CA.newTagResource arn & tags .~ [CA.newTag key value]
answer = CA.newTagResourceResponse 200
fault = AWS.newErrorCode "Conflict"
EOF
cat >"$work/tree/config/aws-grants.json" <<'EOF'
{
  "resources": { "objects": "Objects", "bucket": "The bucket", "mirror": "The mirror" },
  "when": { "fullWalk": "a walk is on" },
  "roles": {
    "pilot": [
      { "action": "s3:GetObject", "resources": ["objects"], "purpose": "Read" },
      { "action": "s3:ListBucket", "resources": ["bucket"], "purpose": "List",
        "condition": { "StringLike": { "s3:prefix": "{prefix}*" } } }
    ],
    "dredger": [
      { "action": "codeartifact:TagResource", "resources": ["mirror"], "purpose": "Mark",
        "when": "fullWalk", "condition": { "Null": { "aws:TagKeys": "false" } } },
      { "action": "codeartifact:ReadFromRepository", "resources": ["mirror"], "purpose": "Read" }
    ]
  }
}
EOF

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

check 'every request has a grant' 0 'every one of 3 kinds' true
check 'a request without a grant' 1 'no role is granted sqs:PurgeQueue' \
  haskell 'import Amazonka.SQS qualified as Q' 'purge = Q.newPurgeQueue url'
check 'a new service' 1 'no role is granted sns:Publish' \
  haskell 'import qualified Amazonka.SNS.Publish as SNS' 'tell = send (SNS.newPublish text)'
check 'an import list' 1 'no role is granted sqs:PurgeQueue' \
  haskell 'import Amazonka.SQS qualified as Q (newPurgeQueue)' 'purge = Q.newPurgeQueue url'
check 'a commented request' 0 'has a grant' \
  haskell 'import Amazonka.SQS qualified as Q' '-- Q.newPurgeQueue is not needed'
check 'another module under the same alias' 0 'has a grant' \
  haskell 'import Data.Queue qualified as Q' 'q = Q.newPurgeQueue'
check 'an import without an alias' 1 'import the service module qualified' \
  haskell 'import Amazonka.SQS (newPurgeQueue)'
check 'an aliased import that is not qualified' 1 'import the service module qualified' \
  haskell 'import Amazonka.SQS as Q (newPurgeQueue)' 'purge = newPurgeQueue url'
check 'the grant that a HEAD needs' 1 'no role is granted s3:GetObject, which the code needs for S3.HeadObject' \
  edit 'del(.roles.pilot[0])'
check 'a grant that nothing needs' 1 'sqs:PurgeQueue is granted, and no request in the code needs it' \
  edit '.roles.pilot[0].action = "sqs:PurgeQueue"'
check 'a wildcard' 1 'not one named action' edit '.roles.pilot[0].action = "s3:*"'
check 'an undefined resource' 1 'pilot, s3:GetObject: resource queue is not defined' \
  edit '.roles.pilot[0].resources = ["queue"]'
check 'no resource' 1 'pilot, s3:GetObject: no resource' edit '.roles.pilot[0].resources = []'
check 'an undefined case' 1 'when always is not defined' edit '.roles.pilot[0].when = "always"'
check 'a mistyped key' 1 'unknown key conditions' edit '.roles.pilot[0].conditions = {}'
check 'a dropped condition' 1 'dredger, codeartifact:TagResource: no condition' edit 'del(.roles.dredger[0].condition)'
check 'a listing without its prefix' 1 'pilot, s3:ListBucket: no condition' edit 'del(.roles.pilot[1].condition)'
check 'a grant without a purpose' 1 'pilot, s3:GetObject: no purpose' edit 'del(.roles.pilot[0].purpose)'
check 'an empty condition' 1 'the condition is not a filled object' edit '.roles.dredger[0].condition = {}'
check 'a repeated grant' 1 'pilot lists s3:GetObject twice' edit '.roles.pilot += [.roles.pilot[0]]'
check 'an unknown role' 1 'unknown role worker' edit '.roles.worker = []'

[ "$fail" -eq 0 ] && echo "aws-grants-check: all cases passed"
exit "$fail"
