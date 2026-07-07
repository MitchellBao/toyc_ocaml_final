#!/usr/bin/env bash
set -eu

cd "$(dirname "$0")/.."

dune build

mkdir -p _build/smoke

for sample in tests/samples/*.tc; do
  name="$(basename "$sample" .tc)"
  out="_build/smoke/$name.s"
  dune exec toyc_compiler -- < "$sample" > "$out"
  grep -q '\.text' "$out"
  grep -q 'main:' "$out"
done

dune exec toyc_compiler -- < tests/samples/global_const.tc > _build/smoke/global_const.s
grep -q '\.data' _build/smoke/global_const.s
grep -q 'g:' _build/smoke/global_const.s

dune exec toyc_compiler -- -opt < tests/samples/control_flow.tc > _build/smoke/control_flow_opt.s
grep -q 'sum_until:' _build/smoke/control_flow_opt.s
