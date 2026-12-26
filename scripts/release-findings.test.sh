#!/usr/bin/env bash
# Deterministic unit test for release-findings.sh. A stub `gh` on PATH serves code scanning
# answers from files, so no network is needed. Run via `task test-scripts`.
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
mkdir "$work/bin"
cat >"$work/bin/gh" <<'STUB'
#!/usr/bin/env bash
path="${!#}"
path="${path#repos/owner/repo/code-scanning/}"
case "$path" in
  analyses\?ref=refs/heads/main\&tool_name=grype*) cat "$TEST_WORK/analyses-grype" ;;
  analyses\?ref=refs/heads/main\&tool_name=osv-scanner*)
    cat "$TEST_WORK/analyses-osv"
    ! grep -q '"message"' "$TEST_WORK/analyses-osv"
    ;;
  alerts\?ref=refs/heads/main\&state=open\&tool_name=grype*)
    [[ " $* " == *" --paginate "* ]] || exit 1
    [ ! -e "$TEST_WORK/no-alerts" ] || { echo '{"message":"no analysis found"}' && exit 1; }
    jq -c '[.[] | select(.tool.name == "grype") | del(.rule.help)]' "$TEST_WORK/alerts"
    ;;
  alerts\?ref=refs/heads/main\&state=open\&tool_name=osv-scanner*) jq -c '[.[] | select(.tool.name == "osv-scanner") | del(.rule.help)]' "$TEST_WORK/alerts" ;;
  alerts/13) ;;
  alerts/*) jq -ce --argjson n "${path#alerts/}" '.[] | select(.number == $n)' "$TEST_WORK/alerts" ;;
  *) echo "unexpected: $*" >&2 && exit 1 ;;
esac
STUB
chmod +x "$work/bin/gh"

ago() { jq -rn --argjson s "$1" 'now - $s | todate'; }
scan() { printf '{"category":"%s","created_at":"%s","commit_sha":"0123456789","error":"%s"}' "$1" "$(ago "$2")" "${3:-}"; }
fresh() {
  printf '[%s,%s,%s]' "$(scan grype 3600)" "$(scan grype-amd64 3600)" "$(scan grype 900000)" >"$work/analyses-grype"
  printf '[%s]' "$(scan osv-hsec 3600)" >"$work/analyses-osv"
  echo '[]' >"$work/alerts"
}
# $1 number, $2 severity (JSON), $3 fix version. The help is grype 0.112.0's own markdown.
grype_alert() {
  jq -n --argjson n "$1" --argjson severity "$2" --arg fix "$3" '{number: $n, html_url: "https://alert/\($n)",
    tool: {name: "grype"}, rule: {description: "finding-\($n)", security_severity_level: $severity,
    help: ("**Vulnerability CVE-1**\n| Severity | Package | Version | Fix Version | Type | Location | Data Namespace | Link |\n"
      + "| --- | --- | --- | --- | --- | --- | --- | --- |\n| high  | zlib  | 1.3.2  | \($fix)  | nix  | x  | nvd:cpe  | l  |\n")}}'
}
osv_alert() {
  jq -n --argjson n "$1" --argjson severity "$2" --arg help "$3" '{number: $n, html_url: "https://alert/\($n)",
    tool: {name: "osv-scanner"}, rule: {description: "finding-\($n)", security_severity_level: $severity, help: $help}}'
}
alerts() { jq -s . >"$work/alerts"; }

fail=0
# $1 name, $2 expected exit, then patterns the output must hold, or must not when led by `!`.
check() {
  local name="$1" want="$2" rc=0 bad=0 pattern
  shift 2
  PATH="$work/bin:$PATH" TEST_WORK="$work" bash "$here/release-findings.sh" owner/repo >"$work/out" 2>&1 || rc=$?
  [ "$rc" = "$want" ] || bad=1
  for pattern in "$@"; do
    case "$pattern" in
      '!'*) ! grep -qF -- "${pattern#!}" "$work/out" || bad=1 ;;
      *) grep -qF -- "$pattern" "$work/out" || bad=1 ;;
    esac
  done
  if [ "$bad" = 0 ]; then
    printf 'ok   - %s\n' "$name"
  else
    printf 'FAIL - %s (exit %s)\n' "$name" "$rc" && cat "$work/out"
    fail=1
  fi
}

fresh
check "asks nothing when every scan is fresh and clean" 0 "Nothing open"

fresh
{ grype_alert 1 '"high"' 1.4; grype_alert 2 '"high"' ''; grype_alert 3 '"medium"' 2.0; grype_alert 4 '"critical"' 3.0; } | alerts
check "lists high and critical findings with a fix, and no others" 3 "#1  high" "fix: 1.4" "#4  critical" "!#2" "!#3"

fresh
{ osv_alert 5 null $'## Remediation\n\n### Fixed Versions\n'; osv_alert 6 '"high"' $'## Remediation\n'; } | alerts
check "lists an unrated advisory with a fix, and leaves out one without" 3 "#5  unrated" "!#6"

fresh
{ grype_alert 7 '"high"' 1.4 | jq '.rule.help = "reworded"'; osv_alert 8 '"high"' "reworded"; } | alerts
check "lists a finding whose fix it cannot read" 3 "#7" "#8" "fix: unknown"

fresh
printf '[%s,%s]' "$(scan grype 3600)" "$(scan grype-amd64 200000)" >"$work/analyses-grype"
check "asks when a scan is out of date" 3 "out of date"

fresh
echo '[]' >"$work/analyses-osv"
check "asks when a scan never ran" 3 "no scan of main found"

fresh
echo '{"message":"no analysis found"}' >"$work/analyses-osv"
check "asks when GitHub answers that a tool has no scan" 3 "no scan of main found"

fresh
echo '{"message":"Not Found"}' >"$work/analyses-osv"
check "fails on any other error from GitHub" 1 "could not read the osv-hsec scans"

fresh
: >"$work/analyses-osv"
check "fails on an empty answer" 1 "could not read the osv-hsec scans"

fresh
printf '[%s]' "$(scan osv-hsec 3600 'bad upload')" >"$work/analyses-osv"
check "asks when GitHub could not process the newest scan" 3 "error: bad upload"

fresh
osv_alert 9 null $'## Remediation\n\n### Fixed Versions\n' | jq '.rule.description = "a\u001b[2Jb"' | alerts
check "prints no control character from an advisory" 3 "a [2Jb" "!"$'\033'

fresh
touch "$work/no-alerts"
check "asks when GitHub has no analysis to list alerts from" 3 "grype: GitHub has no analysis"
rm "$work/no-alerts"

fresh
grype_alert 13 '"high"' 1.4 | alerts
check "fails on an empty answer for one alert" 1 "could not parse alert 13"

fresh
rm "$work/alerts"
check "fails when it cannot read the alerts" 1 "could not read the open grype alerts"

exit "$fail"
