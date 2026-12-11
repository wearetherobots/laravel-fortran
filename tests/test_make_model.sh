#!/usr/bin/env bash
# fortisan make:model, exercised in a throwaway copy of the project (it writes files and runs make).
set -u
cd "$(dirname "$0")/.."
make --no-print-directory fortisan >/dev/null || exit 1
tmp=$(mktemp -d); trap 'rm -rf "$tmp"' EXIT
tar --exclude=./.git --exclude=./build -cf - . | tar -xf - -C "$tmp"
cd "$tmp"
pass=0; fail=0
ok() { if eval "$2"; then pass=$((pass+1)); echo "  PASS  $1"; else fail=$((fail+1)); echo "  FAIL  $1"; fi; }

out=$(./fortisan make:model Experiment --columns=name:64,flops:12 2>&1); rc=$?
ok "1 creates app/Models/experiment.f90" '[ $rc -eq 0 ] && [ -f app/Models/experiment.f90 ]'
ok "1 module app_models_experiment"      'grep -q "^module app_models_experiment$" app/Models/experiment.f90'
ok "1 experiment() returns the model"    'grep -qF "function experiment() result(m)" app/Models/experiment.f90 && grep -qF "m = model('"'"'experiments'"'"', [column('"'"'name'"'"', 64), column('"'"'flops'"'"', 12)])" app/Models/experiment.f90'
ok "5 prints RECL"                       'grep -qF "RECL=76" <<<"$out"'
ok "5 hints database/migrate.f90"        'grep -qF "database/migrate.f90" <<<"$out"'

build=$(make 2>&1); rc=$?
ok "2 make compiles without warnings"    '[ $rc -eq 0 ] && ! grep -qE "Warning:|Error" <<<"$build" && [ -f build/app/Models/experiment.o ]'

echo "! existing" > app/Models/existingmodel.f90
out=$(./fortisan make:model ExistingModel --columns=name:32 2>&1); rc=$?
ok "3 refuses to overwrite (exit 1)"     '[ $rc -eq 1 ] && grep -q "ERROR" <<<"$out" && [ "$(cat app/Models/existingmodel.f90)" = "! existing" ]'

for bad in "--columns=" "--columns=name:abc" "--columns=name:0" "--columns=name:-3" "--columns=name" "--columns=:4" ""; do
  out=$(./fortisan make:model Test $bad 2>&1); rc=$?
  ok "4 rejects '$bad'"                  '[ $rc -eq 1 ] && grep -q "ERROR" <<<"$out" && [ ! -f app/Models/test.f90 ]'
done

out=$(./fortisan make:model Test --columns=name:32 2>&1)
ok "5 RECL is the sum of widths"         'grep -qF "RECL=32" <<<"$out"'

ok "6 help lists make:model"             './fortisan help | grep -q "make:model"'

echo "  $pass passed, $fail failed"
[ "$fail" -eq 0 ]
