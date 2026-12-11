#!/usr/bin/env bash
# End-to-end tests for update and soft delete: PUT/DELETE, real and spoofed via _method.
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
reject() { # name haystack needle
  if grep -qF -- "$3" <<<"$2"; then fail=$((fail+1)); echo "  FAIL  $1 (unexpected: $3)"
  else pass=$((pass+1)); echo "  PASS  $1"; fi
}

./bin/migrate --seed >/dev/null
token=$(printf 'x%.0s' {1..40}) # any 32+ char value works; it only has to match the cookie
cookie="XSRF-TOKEN=$token"

out=$(cgi POST /papers/1 "_method=PUT&title=Spoofed" "")
expect "spoofed PUT without token is 419" "$out" "Status: 419"

out=$(cgi POST /papers/1 "_method=PUT&title=Spoofed&_token=$token" "$cookie")
expect "spoofed PUT redirects to record"  "$out" "Location: /papers/1"
out=$(cgi GET /papers/1 "")
expect "spoofed PUT changed the title"    "$out" "Spoofed"
expect "spoofed PUT kept the author"      "$out" "J. W. Backus et al."

out=$(cgi PUT /papers/3 "year=1966&_token=$token" "$cookie")
expect "PUT /papers/3 redirects"          "$out" "Location: /papers/3"
out=$(cgi GET /papers/3 "")
expect "PUT changed only the year"        "$out" "Cooley"
expect "PUT year persisted"               "$out" "1966"

out=$(cgi POST /papers/2 "_method=DELETE&_token=$token" "$cookie")
expect "spoofed DELETE redirects /papers" "$out" "Location: /papers"
out=$(cgi GET /papers/2 "")
expect "deleted record is 404"            "$out" "Status: 404"
out=$(cgi GET /papers "")
reject "index skips deleted record"       "$out" "Equation of State"
out=$(cgi GET /api/papers "")
expect "API count skips deleted record"   "$out" '"count":4'

out=$(cgi DELETE "/papers/4?_token=$token" "" "$cookie")
expect "DELETE /papers/4 redirects"       "$out" "Location: /papers"
out=$(cgi DELETE "/papers/4?_token=$token" "" "$cookie")
expect "DELETE twice is 404"              "$out" "Status: 404"

out=$(cgi POST /papers "title=After+Delete&year=2026&_token=$token" "$cookie")
expect "ids never shift after delete"     "$out" "Location: /papers/6"

./bin/migrate --seed >/dev/null
echo
echo "  E2E CRUD: $pass passed, $fail failed"
[ "$fail" -eq 0 ]
