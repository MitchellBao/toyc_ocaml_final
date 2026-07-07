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
if awk '/^sum_until:/{inside=1} /^\.global main/{inside=0} inside && /[ls]w t[0-6], 0\(sp\)/{found=1} END{exit found ? 0 : 1}' _build/smoke/control_flow_opt.s; then
  echo "control_flow_opt still spills temporary expression values to stack" >&2
  exit 1
fi
if awk '/^sum_until:/{inside=1} /^\.global main/{inside=0} inside && /[ls]w t[0-6], -[0-9]+\(s0\)/{found=1} END{exit found ? 0 : 1}' _build/smoke/control_flow_opt.s; then
  echo "control_flow_opt still stores hot local variables on the stack" >&2
  exit 1
fi

dune exec toyc_compiler -- -opt < tests/samples/const_fold.tc > _build/smoke/const_fold_opt.s
grep -q 'li t0, 8' _build/smoke/const_fold_opt.s
if grep -q 'mul ' _build/smoke/const_fold_opt.s || grep -q 'add t0' _build/smoke/const_fold_opt.s; then
  echo "const_fold_opt still contains foldable arithmetic" >&2
  exit 1
fi

dune exec toyc_compiler -- < tests/samples/forward_call.tc > _build/smoke/forward_call.s
grep -q '^f:' _build/smoke/forward_call.s
grep -q 'call f' _build/smoke/forward_call.s

dune exec toyc_compiler -- -opt < tests/samples/call_expr.tc > _build/smoke/call_expr_opt.s
grep -q 'call f' _build/smoke/call_expr_opt.s
grep -Eq 'addi? t0' _build/smoke/call_expr_opt.s

dune exec toyc_compiler -- -opt < tests/samples/side_effect_opt.tc > _build/smoke/side_effect_opt.s
grep -q 'call inc' _build/smoke/side_effect_opt.s

dune exec toyc_compiler -- -opt < tests/samples/global_mutation.tc > _build/smoke/global_mutation_opt.s
grep -q 'call setg' _build/smoke/global_mutation_opt.s
grep -q 'la t1, g' _build/smoke/global_mutation_opt.s

dune exec toyc_compiler -- -opt < tests/samples/large_imm.tc > _build/smoke/large_imm_opt.s
if grep -Eq 'addi [^,]+, [^,]+, -?[0-9]{4,}' _build/smoke/large_imm_opt.s; then
  echo "large_imm_opt contains an addi immediate outside the 12-bit range" >&2
  exit 1
fi

dune exec toyc_compiler -- -opt < tests/samples/many_variables.tc > _build/smoke/many_variables_opt.s
if grep -Eq '[ls]w [^,]+, -?[0-9]{4,}\\([^)]*\\)' _build/smoke/many_variables_opt.s; then
  echo "many_variables_opt contains a stack offset outside the 12-bit range" >&2
  exit 1
fi
