#!/usr/bin/env bash
#
# List what the vulnerability scans hold open against `main` that a dependency refresh could
# fix, so the maintainer sees it before cutting a tag. `init-release.sh` runs this, and
# `task release-findings` runs it alone.
#
# It reads GitHub code scanning rather than scanning again, so an alert dismissed there with
# a reason stays off the list. An unrated finding, or one whose fix it cannot read, is
# listed: the reader decides, never a parsing gap.
#
# Usage: scripts/release-findings.sh <owner/name>
# Exit:  0 nothing to decide, 3 something to decide, anything else could not read the scans.
set -euo pipefail

repo="${1:?usage: release-findings.sh <owner/name>}"
ref="refs/heads/main"
# The scans run daily. Two days lets one failed night pass.
max_age_seconds=$((48 * 3600))

die() {
  printf 'release-findings: %s\n' "$*" >&2
  exit 1
}

api() { gh api "${@:2}" "repos/$repo/code-scanning/$1"; }

# Prints the list, or `null` when GitHub answers that no analysis exists, which it sends as a
# 404. Any other error, and any answer that is not a list, fails.
api_list() {
  local body rc=0
  body="$(api "$@")" || rc=$?
  if [ "$rc" != 0 ]; then
    [ "$(jq -r '.message? // empty' <<<"$body" 2>/dev/null)" = "no analysis found" ] || return "$rc"
    echo null
    return 0
  fi
  # Pages can arrive as one array each.
  jq -ces 'if length > 0 and all(type == "array") then add else error("not a list") end' <<<"$body"
}

decide=0
now="$(date -u +%s)"

# $1 tool name, $2 the category its workflow uploads under.
report_scan() {
  local answer newest state
  answer="$(api_list "analyses?ref=$ref&tool_name=$1&per_page=100")" || die "could not read the $2 scans"
  newest="$(jq -c --arg category "$2" \
    '[.[]? | select(.category == $category)] | max_by(.created_at) // empty' <<<"$answer")" ||
    die "could not parse the $2 scans"
  if [ -z "$newest" ]; then
    printf '  %-14s no scan of main found\n' "$2"
    decide=1
    return 0
  fi
  state="$(jq -r --argjson now "$now" --argjson max "$max_age_seconds" '
    if (.error // "") != "" then "error: \(.error | gsub("\\p{Cc}"; " "))"
    elif $now - (.created_at | fromdateiso8601) > $max then "out of date"
    else "ok" end' <<<"$newest")" || die "could not read the newest $2 scan"
  [ "$state" = ok ] || decide=1
  printf '  %-14s %s  %s\n' "$2" "$(jq -r '"\(.created_at) at \(.commit_sha[0:8])"' <<<"$newest")" "$state"
}

# grype writes a `Fix Version` table column, and osv-scanner a `Fixed Versions` table.
read -r -d '' finding <<'JQ' || true
def cells: split("|") | map(gsub("^\\s+|\\s+$"; ""));
def fix:
  (.rule.help // "") as $help
  | if .tool.name == "grype" then
      ($help | split("\n") | map(select(startswith("|")) | cells)) as $rows
      | ($rows[0] // [] | index("Fix Version")) as $column
      | if $column == null or ($rows | length) < 3 then "unknown"
        elif $rows[2][$column] == "" then "none"
        else $rows[2][$column] end
    elif ($help | contains("## Remediation") | not) then "unknown"
    elif ($help | contains("### Fixed Versions")) then "listed in the alert"
    else "none" end;
# Advisory text is third-party, so no control character of it reaches the terminal.
def plain: gsub("\\p{Cc}"; " ");
(if length == 1 then .[0] else error("not one alert") end)
| (.rule.security_severity_level // "unrated") as $severity
| fix as $fix
| select(($severity | IN("critical", "high", "unrated")) and $fix != "none")
| "  #\(.number)  \($severity)  \(.rule.description | plain)\n"
  + "       fix: \($fix | plain)  \(.html_url)"
JQ

printf 'Vulnerability scans of main\n'
report_scan grype grype
report_scan grype grype-amd64
report_scan osv-scanner osv-hsec

findings=""
for tool in grype osv-scanner; do
  answer="$(api_list "alerts?ref=$ref&state=open&tool_name=$tool&per_page=100" --paginate)" ||
    die "could not read the open $tool alerts"
  if [ "$answer" = null ]; then
    findings+="  $tool: GitHub has no analysis to list alerts from"$'\n'
    continue
  fi
  numbers="$(jq -r '.[].number' <<<"$answer")" || die "could not parse the open $tool alerts"
  # The list omits the rule help, which names the fix, so each alert is read on its own.
  for number in $numbers; do
    answer="$(api "alerts/$number")" || die "could not read alert $number"
    line="$(jq -rs "$finding" <<<"$answer")" || die "could not parse alert $number"
    [ -z "$line" ] || findings+="$line"$'\n'
  done
done

if [ -n "$findings" ]; then
  printf '\nOpen, rated high or critical or not rated, with a fix\n%s' "$findings"
  decide=1
else
  printf '\nNothing open that is rated high or critical, or not rated, and has a fix\n'
fi

[ "$decide" = 0 ] || exit 3
