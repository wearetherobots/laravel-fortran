#!/usr/bin/env bash
# End-to-end tests: drive public/index.cgi exactly as a CGI server would.
set -u
cd "$(dirname "$0")/.."
export APP_BASE_PATH="$PWD"
pass=0; fail=0

cgi() { # method uri [body] [cookie]
  env -i APP_BASE_PATH="$APP_BASE_PATH" REQUEST_METHOD="$1" REQUEST_URI="$2" \
    CONTENT_TYPE="application/x-www-form-urlencoded" CONTENT_LENGTH="${#3}" HTTP_COOKIE="${4:-}" \
    ./public/index.cgi <<<"${3:-}"
}
expect() { # name haystack needle
  if grep -qF -- "$3" <<<"$2"; then pass=$((pass+1)); echo "  PASS  $1"
  else fail=$((fail+1)); echo "  FAIL  $1 (expected: $3)"; fi
}

./bin/migrate --seed >/dev/null

out=$(cgi GET / "")
expect "home renders"                 "$out" "Status: 200 OK"
expect "home shows the compiler"      "$out" "GCC version"
expect "punch-card headers"           "$out" "X-Punch-Card-Columns: 80"
expect "CSRF cookie is issued"        "$out" "Set-Cookie: XSRF-TOKEN="
expect "F8.3 renders pi"              "$out" "3.142"

out=$(cgi GET /papers "")
expect "papers index lists Backus"    "$out" "The FORTRAN Automatic Coding System"
expect "I3.3 zero-pads ids"           "$out" "<td>001</td>"

out=$(cgi GET /papers/3 "")
expect "show page finds record 3"     "$out" "Cooley"
out=$(cgi GET /papers/99 "")
expect "missing record is 404"        "$out" "Status: 404"

out=$(cgi GET "/papers?utm_source=reddit" "")
expect "IMPLICIT NONE says 422"       "$out" "Status: 422"
expect "IMPLICIT NONE names the var"  "$out" "utm_source"

out=$(cgi GET /api/papers "")
expect "JSON API"                     "$out" '"indexed_from":1'

out=$(cgi GET "/benchmark?n=64" "")
expect "benchmark reports GFLOPS"     "$out" '"gflops":'

out=$(cgi POST /papers "title=Hello&year=2026" "")
expect "POST without token is 419"    "$out" "Status: 419"

token=0123456789abcdef0123456789abcdef01234567
out=$(cgi POST /papers "title=Laravel+for+FORTRAN&author=WATR&year=2026&_token=$token" "XSRF-TOKEN=$token")
expect "POST with token redirects"    "$out" "Location: /papers/6"
out=$(cgi GET /papers/6 "")
expect "new record persisted"         "$out" "Laravel for FORTRAN"

out=$(cgi DELETE /papers "")
expect "wrong verb is 405"            "$out" "Status: 405"

./bin/migrate --seed >/dev/null
echo
echo "  E2E: $pass passed, $fail failed"
[ "$fail" -eq 0 ]
