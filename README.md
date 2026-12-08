# CS 496 - Principles of Programming Languages (OCaml)

Interpreters for the course's languages (ARITH, LET, PROC, REC, EXPLICIT-REFS) plus OCaml homework on automata, trees and graphs.

## How to run

Needs OCaml, dune, menhir, OUnit2 and the course's `parser_plaf` library (from the PLaF repository). With `parser_plaf` in the same dune workspace:

```bash
dune runtest
```

The interpreters match the Spring 2023 version of `parser_plaf` (`emptylist`/`emptytree` written without parentheses).

## Projects

| Project | Changes | Checked |
|---|---|---|
| [ARITH with avg](arith_with_avg_stub/) | 1 fix | 6 tests pass. |
| [HW3](hw3/) | 3 fixes | test.ml 36, test_20s.ml 34, student_test.ml 17: all pass. |
| [HW4](hw4/stub/) | 4 fixes | 12 tests pass; all `.exr` programs give correct results. |
| [REC with mutual recursion](recm_stub/) | 1 fix | 12 tests pass (even/odd and others). |
| [LET interpreter](let/) | 1 fix | 6 tests pass. |
| hw1.ml | 3 fixes | Assertions on the sample automata. |
| hw2.ml | 1 fix | Assertions on the sample trees. |
| gt.ml | 1 fix | Assertions on the sample tree. |
| ll.ml, q1a.ml | 1 fix | - |

## Changes in detail

The original code and structure were kept; each item below says what was wrong and what was done.

### ARITH with avg

Folder: [`arith_with_avg_stub/`](arith_with_avg_stub/)

Arithmetic expressions plus `avg(e1, ..., en)`.

- Did not compile: `return error "wrong"`, and `eval_exprs []` returned a plain list. `Avg` also averaged the expressions instead of their values. Fixed and added tests.

*Checked:* 6 tests pass.

### HW3 - PROC with lists, trees, records and tuples

Folder: [`hw3/`](hw3/)

- Did not compile: the `IsEmpty` match had no begin/end and swallowed the following cases, and its `_` case came first so it could never return true. It now works on lists and trees.
- `EmptyList`/`EmptyTree` patterns were missing their argument.
- Implemented the `Record`, `Proj`, `Tuple` and `Untuple` cases that were left as `failwith "implement me"`.

*Checked:* test.ml 36, test_20s.ml 34, student_test.ml 17: all pass.

### HW4 - EXPLICIT-REFS with mutable records

Folder: [`hw4/stub/`](hw4/stub/)

Includes the linked-list and binary-tree programs (`.exr`).

- Did not compile (`return PairVal(...)` without parentheses).
- Field names were compared with `==` (physical equality), so lookups usually failed; `Proj` dereferenced every field, even immutable ones; `SetField` allowed writing immutable fields.
- `bt_add.exr`, `bt_find.exr`, `bt_max.exr` were `(* complete *)` stubs; implemented them.
- Removed a stray empty file named `=`; updated `dune-project` so it builds with current dune/menhir.

*Checked:* 12 tests pass; all `.exr` programs give correct results.

### REC with mutual recursion

Folder: [`recm_stub/`](recm_stub/)

- The environment type had been changed for groups of mutually recursive functions, but `extend_env_rec`, `apply_env` and the printer still used the old shape, so it did not compile, and `Letrec` only accepted one function. Implemented mutual recursion.

*Checked:* 12 tests pass (even/odd and others).

### LET interpreter

Folder: [`let/`](let/)

- Updated `dune-project` so it builds with current dune/menhir.

*Checked:* 6 tests pass.

### hw1.ml - finite automata

- `non_empty` was `failwith "not yet"`; implemented it.
- `reachable` listed the start state last (the comment said so); rewrote it as a breadth-first search.
- `remove_dead_states` also drops transitions into removed states.

*Checked:* Assertions on the sample automata.

### hw2.ml - decision trees

- `replace_leaf_at` always failed: its catch-all case came before the `Node` case.

*Checked:* Assertions on the sample trees.

### gt.ml - general trees

- `paths_to_leaves` returned node values instead of child positions; `is_leaf_perfect` required every child of the root to be a leaf; `degree` only looked at the root.

*Checked:* Assertions on the sample tree.

### ll.ml, q1a.ml - lecture/quiz exercises

- Implemented the `failwith "implement"` stubs: `nth`, `last`, `string_of_ll`, `nodes`, `reachable`.

### Repository housekeeping

Committed `_build/` directories were removed from git and are ignored.
