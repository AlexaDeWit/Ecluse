#!/usr/bin/env bash
# Check config/aws-grants.json, the one home of the AWS permissions each role needs. The manual's
# tables render from it. Every kind of AWS request the code builds must have a grant, and every
# grant must belong to a request.
#
# It cannot tell which role sends a request, which resource the request names, or whether a condition
# is right, so a reviewer still has to check those.
set -euo pipefail

grants=config/aws-grants.json
sources=(app src core/src runtime/src)
bad=0
complain() {
  printf '%s\n' "$*" >&2
  bad=1
}

# The code builds no AWS request for these, so nothing below can vouch for them: package reads and
# uploads go over the registry protocols, and AWS checks the rest while it serves another request.
unseen=(
  codeartifact:ReadFromRepository codeartifact:PublishPackageVersion
  sts:GetServiceBearerToken kms:Decrypt kms:GenerateDataKey
)
# Without its condition, each of these grants more than the role needs.
conditioned='["codeartifact:TagResource", "codeartifact:UntagResource", "s3:ListBucket",
  "sts:GetServiceBearerToken"]'
# Service types whose constructors look like a request's.
not_requests=(CodeArtifact.Tag)

shape="$(jq -r --argjson conditioned "$conditioned" '
  def known($map; $kind): if $map[.] then empty else "\($kind) \(.) is not defined" end;
  . as $file
  | (.roles | keys - ["dredger", "mirror", "pilot", "proxy"] | .[] | "unknown role \(.)"),
    (.roles | to_entries[] | .key as $role | .value
      | (group_by([.action, .when])[] | select(length > 1) | "\($role) lists \(.[0].action) twice"),
        (.[] | "\($role), \(.action // "a row without an action"): " as $at
          | (keys - ["action", "condition", "purpose", "resources", "when"] | .[] | "\($at)unknown key \(.)"),
            (if (.action // "") | test("^[a-z0-9]+:[A-Za-z0-9]+$") then empty else "\($at)not one named action" end),
            (if (.purpose // "") == "" then "\($at)no purpose" else empty end),
            (if (.resources // []) == [] then "\($at)no resource" else empty end),
            (if has("condition") and ((.condition | type) != "object" or .condition == {})
              then "\($at)the condition is not a filled object" else empty end),
            (if (.action | IN($conditioned[])) and (has("condition") | not)
              then "\($at)no condition" else empty end),
            ((.resources // [])[] | known($file.resources; "\($at)resource")),
            (if has("when") then .when | known($file.when; "\($at)when") else empty end)))
' "$grants")"
[[ -z "$shape" ]] || complain "$shape"

granted="$(jq -r '.roles[][].action' "$grants" | sort -u)"

# One "Service.Name" line for each request constructor, found through the module's import alias.
requests=""
while IFS= read -r file; do
  while IFS= read -r line; do
    if [[ "$line" != *' qualified '* || ! "$line" =~ ^import\ +(qualified\ +)?Amazonka\.([A-Za-z0-9]+)[A-Za-z0-9.]*\ +(qualified\ +)?as\ +([A-Za-z0-9.]+)(\ +\(.*)?$ ]]; then
      complain "$file: import the service module qualified and with an alias, so this check can read it: $line"
      continue
    fi
    service="${BASH_REMATCH[2]}" alias="${BASH_REMATCH[4]//./\\.}"
    requests+="$(grep -v '^ *--' "$file" |
      { grep -oE "(^|[^A-Za-z0-9_.])$alias\.new[A-Z][A-Za-z0-9]*" || true; } |
      sed -E "s/.*\.new/$service./")"$'\n'
  done < <(grep -E '^import +(qualified +)?Amazonka\.' "$file" |
    grep -vE '^import +(qualified +)?Amazonka\.(Auth|Data|Env|Types)\b')
done < <(grep -rlE '^import +(qualified +)?Amazonka\.' --include='*.hs' "${sources[@]}")
requests="$(sort -u <<<"$requests" | grep -vE '^$|Response$' | grep -vxF "$(printf '%s\n' "${not_requests[@]}")")" || true
[[ -n "$requests" ]] || complain "no AWS request found under ${sources[*]}"

needed=""
while IFS= read -r request; do
  [[ -n "$request" ]] || continue
  service="${request%%.*}" name="${request#*.}"
  case "$request" in
    S3.HeadObject) name=GetObject ;;
    S3.ListObjectsV2) name=ListBucket ;;
  esac
  action="$(tr '[:upper:]' '[:lower:]' <<<"$service"):$name"
  needed+="$action"$'\n'
  grep -qxF "$action" <<<"$granted" ||
    complain "$grants: no role is granted $action, which the code needs for $request"
done <<<"$requests"

while IFS= read -r action; do
  complain "$grants: $action is granted, and no request in the code needs it"
done < <(grep -vxF -e "$(printf '%s\n' "${unseen[@]}")" <<<"$granted" | grep -vxF -e "${needed%$'\n'}" || true)

[[ "$bad" -ne 0 ]] || echo "aws-grants-check: every one of $(wc -l <<<"$requests") kinds of AWS request has a grant"
exit "$bad"
