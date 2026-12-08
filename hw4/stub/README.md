# HW4 - EXPLICIT-REFS with mutable records

Includes the linked-list and binary-tree programs (`.exr`).

## What was changed

- Did not compile (`return PairVal(...)` without parentheses).
- Field names were compared with `==` (physical equality), so lookups usually failed; `Proj` dereferenced every field, even immutable ones; `SetField` allowed writing immutable fields.
- `bt_add.exr`, `bt_find.exr`, `bt_max.exr` were `(* complete *)` stubs; implemented them.
- Removed a stray empty file named `=`; updated `dune-project` so it builds with current dune/menhir.

## How it was checked

12 tests pass; all `.exr` programs give correct results.

Part of [CS496](../../README.md).
