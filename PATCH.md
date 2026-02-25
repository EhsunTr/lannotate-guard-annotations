# Patch: Annotation-Based Guard System for Short-Circuit Label Safety

## Summary

This patch introduces an **annotation-based guard system** for the Lannotate
Frama-C plugin.  It allows developers to explicitly declare short-circuit
guard dependencies in source comments so that generated coverage labels are
provably safe — no dereference of a potentially-NULL pointer, no out-of-bounds
array access.

We initially explored a pattern-matching approach, tuning guard detection to the
specific expression shapes found in a particular codebase.  That approach was
also time-consuming and exhaustive to maintain, and proved non-generic: each new codebase or expression shape
required a new special case, and there was no guarantee of completeness for code
written elsewhere.  We therefore decided to adopt the annotation-based approach
described here, making guard specification explicit, portable, and independent of
any particular codebase.

---

## Problem

When Lannotate generates labels for CC, MCC, GACC, CACC, RACC, or GICC criteria
for a logical expression such as

```c
if (ptr && ptr->field && ptr->field->data)
```

it must ensure that every generated label is safe to execute.  Under
short-circuit evaluation, `ptr->field` is only reached when `ptr` is
non-NULL, and `ptr->field->data` is only reached when both `ptr` and
`ptr->field` are non-NULL.  Without capturing these dependencies a naïvely
generated label like

```c
pc_label(ptr->field->data);   // UNSAFE — segfaults if ptr is NULL
```

is a runtime hazard.

The automatic detection worked syntactically: it recognised patterns such as
`p && p->field` and reordered or stripped atoms accordingly.  As the
expressions became more complex (multi-level nesting, macros, OR-chains,
precomputed boolean guards, array bounds checks) the heuristic accumulated
over a dozen special cases, each with its own edge conditions.

---

## Solution

A lightweight annotation placed in a comment on the line immediately before the
`if` statement declares which atoms guard which:

```
// Lannotate guard: <chain>
```

### Annotation syntax

| Syntax | Meaning |
|--------|---------|
| `1->2` | atom 1 guards atom 2 (AND-chain: atom 2 is safe only when atom 1 is true) |
| `1->2->3` | atom 1 guards atom 2, atom 2 guards atom 3 (transitive) |
| `!1->2` | atom 2 is safe only when atom 1 is **false** (OR-chain guard) |
| `1->2; 3->4` | two independent chains in the same expression |
| `1->3; 1->4; 2->3` | one atom guarding multiple targets; multiple guards for one target |

Atoms are numbered left-to-right starting at 1.

### Examples

```c
// AND-chain: ptr is NULL-guard for ptr->next
// Lannotate guard: 1->2
if (ptr && ptr->next) { ... }

// Three-level chain
// Lannotate guard: 1->2->3
if (ptr && ptr->next && ptr->next->value > 0) { ... }

// OR-chain: skip encodes "q is invalid"; atom 2 only reachable when skip is false
// Lannotate guard: !1->2
if (skip || p->value >= q->value) { ... }

// Two independent chains, one free atom in the middle
// Lannotate guard: 1->2; 4->5
if (a && a->value > 0 && x > 0 && b && b->value > 0) { ... }

// One pointer guards two fields; an OR flag guards the first field
// Lannotate guard: 1->3 ; 1->4 ; 2->3
if (e && (del || e->num != num || e->tag != tag)) { ... }
```

---

## Files Changed

### `l_logical.ml`

All changes are confined to `l_logical.ml`.  No other module was modified.

New functions:

| Function | Purpose |
|----------|---------|
| `parse_guard_annotation` | Reads the `// Lannotate guard:` comment from the source line of the `if` expression and returns a structured `guard_annotation` record. |
| `build_guards_for_atom` | Given an atom index, walks the chain list transitively and returns the conjunction of all required guard atoms. |
| `collect_guardians` | Collects all (guardian, negated) pairs for a given atom index. |
| `collect_dependents` | Collects all atom indices that a given atom guards. |

Modified label-generation functions — each criterion has its own annotated dispatch path:

| Criterion | Function(s) | Notes |
|-----------|-------------|-------|
| GACC | `gen_labels_gacc_for_annotated` | Called from `gen_labels_gacc`; emits one shared positive label then per-atom negative labels |
| CACC | `gen_neg_cacc_for_annotated` | Called from `gen_labels_cacc`; distinct from GACC — shares a single `pa` binding across all atoms, generates one `pb` per atom |
| RACC | `gen_labels_racc_for_annotated` | Called from `gen_labels_racc`; handles negated-guardian (OR-chain) and positive-guardian (AND-chain) cases |
| GICC | `gen_exprs_gicc_for_annotated` | Called from `gen_labels_gicc`; deduplicates structurally identical guard expressions after annotation-safety transformations |
| CC | `apply_ncc` (n=1) | Guard annotation is applied inside the shared `apply_ncc` path; atoms outside the declared range are treated as unguarded |
| MCC | `apply_ncc` (n=0) | Same shared path as CC; n=0 selects all-subsets (full MCC) mode |

The unannotated code paths are **unchanged**: expressions without a
`// Lannotate guard:` comment continue to use the existing automatic detection.

### `tests/labels/test_short_circuit.c`  *(new)*

Thirteen self-contained test cases covering:

| Test | Pattern |
|------|---------|
| `test_basic` | Simple two-atom AND-chain (`1->2`) |
| `test_three_atoms` | Three-level AND-chain (`1->2->3`) |
| `test_array` | Array bounds check (`1->2->3`) |
| `test_negated_guard` | AND-chain with struct flags field |
| `test_array_deref` | Pointer arithmetic dereference |
| `test_comparison_deref` | Dereference inside a comparison |
| `test_bitwise` | Bitwise operation with guard |
| `test_nested_pointers` | Multi-level nested pointers with mixed OR/AND (`4->5->6`) |
| `test_two_chains` | Two independent chains with a free atom (`1->2; 4->5`) |
| `test_bool_guard` | OR-chain with precomputed boolean guard (`!1->2`) |
| `test_or_null_guards` | Two independent OR null-check chains (`1->2; 3->4`) |
| `test_multi_guard` | One atom guarding two targets plus an OR guard (`1->3; 1->4; 2->3`) |
| `test_macro_guard` | Macro-expanded condition (exercises `eloc` fix and bounds check) |

---

## Bug Fixes Included

Two implementation bugs are also fixed in this patch (previously undocumented):

### GICC always-inactive bug fix

`gen_labels_gicc_for` computed the Shannon cofactors incorrectly: both
`factor0` and `factor1` used `one()` as the replacement value:

```ocaml
let factor0 = replace ~whole ~part ~repl:(one ()) in  (* BUG: should be zero() *)
let factor1 = replace ~whole ~part ~repl:(one ()) in
let inactive = iff factor0 factor1 in                 (* iff(1,1) = always true *)
```

With `factor0 = whole[part := 1]` and `factor1 = whole[part := 1]`, the
two cofactors are always identical, so `inactive` is always `true`.  Every
atom was reported as inactive regardless of its actual role in the expression,
producing unsound labels.

**Fix**: use `zero()` for `factor0` (the "part is false" cofactor):

```ocaml
let factor0 = replace ~whole ~part ~repl:(zero ()) in
let factor1 = replace ~whole ~part ~repl:(one ()) in
```

### RACC out-of-memory fix

`gen_labels_racc_for` filtered the `atoms` list to exclude the current
atom using OCaml's structural comparison operator `<>`:

```ocaml
let atoms_without_current = List.filter (fun a -> part <> a) atoms
```

CIL `exp` records can contain shared AST sub-trees with back-edges.
Structural comparison (`<>`) performs a full recursive traversal of the
expression tree, which degenerates to exponential time (and ultimately
exhausts memory) on pointer-typed atoms with deeply shared sub-nodes.

**Fix**: use physical identity (`!=`) instead, which is O(1) and correct
because all atoms originate from the same `atomic_conditions` list:

```ocaml
let atoms_without_current = List.filter (fun a -> part != a) atoms
```

---

## Backwards Compatibility

- Expressions **without** a `// Lannotate guard:` annotation are processed
  exactly as before.
- All existing test oracles pass unchanged.
- The annotation syntax is additive: it can be adopted incrementally, one
  expression at a time.

---

## Testing

Build and run:

```bash
dune build @install && dune install
frama-c -lannot=MCC tests/labels/test_short_circuit.c
```

Expected: **96 labels created**, no errors.

