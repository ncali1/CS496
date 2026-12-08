# ARITH with avg

Arithmetic expressions plus `avg(e1, ..., en)`.

## What was changed

- Did not compile: `return error "wrong"`, and `eval_exprs []` returned a plain list. `Avg` also averaged the expressions instead of their values. Fixed and added tests.

## How it was checked

6 tests pass.

Part of [CS496](../README.md).
