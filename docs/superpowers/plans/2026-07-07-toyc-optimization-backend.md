# ToyC Optimization Backend Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Improve the ToyC compiler's `-opt` performance path while preserving the current frontend and functional behavior.

**Architecture:** Keep the proven parser, AST, semantic checker, and baseline RISC-V backend. Port the high-value ideas from the reference compiler into the current optimizer and code generator: local common subexpression elimination, pure dead code deletion, stronger algebraic simplification, tail-recursive self-call lowering, and better register/instruction use.

**Tech Stack:** OCaml, dune, ocamllex, menhir, shell smoke tests, RISC-V assembly generation.

---

### Task 1: Add Optimization Regression Samples

**Files:**
- Create: `tests/samples/cse.tc`
- Create: `tests/samples/dead_code.tc`
- Create: `tests/samples/tail_rec.tc`
- Modify: `tests/smoke.sh`

- [ ] Add focused source programs for repeated pure expressions, removable pure dead code, and tail-recursive self-calls.
- [ ] Extend smoke tests to inspect generated optimized assembly for eliminated duplicate arithmetic, removed unreachable/pure code, and self-recursive tail calls lowered to jumps.

### Task 2: Strengthen AST Optimizer

**Files:**
- Modify: `lib/optimizer.ml`

- [ ] Add structural expression keys and purity/read/write analysis.
- [ ] Add per-statement local common subexpression elimination by introducing compiler-generated temporaries for repeated pure nontrivial expressions.
- [ ] Add backward dead code elimination for pure expression statements, unused declarations, and overwritten assignments.
- [ ] Preserve function-call expressions and control-flow statements conservatively.

### Task 3: Improve RISC-V Code Generation

**Files:**
- Modify: `lib/riscv.ml`

- [ ] Add current function metadata to the codegen environment.
- [ ] Add a stable function-body entry label after parameter initialization.
- [ ] Lower `return f(args)` where `f` is the current function into argument reassignments and a jump to the entry label.
- [ ] Add simple immediate and power-of-two multiplication instruction selection without changing signed division semantics.

### Task 4: Verify, Commit, and Push

**Files:**
- All changed files

- [ ] Run `dune build`.
- [ ] Run `bash tests/smoke.sh`.
- [ ] Inspect optimized assembly for the new samples.
- [ ] Commit the implementation.
- [ ] Push to `origin main` and `origin main:master`.
