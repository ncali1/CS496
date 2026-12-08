# HW3 - PROC with lists, trees, records and tuples

## What was changed

- Did not compile: the `IsEmpty` match had no begin/end and swallowed the following cases, and its `_` case came first so it could never return true. It now works on lists and trees.
- `EmptyList`/`EmptyTree` patterns were missing their argument.
- Implemented the `Record`, `Proj`, `Tuple` and `Untuple` cases that were left as `failwith "implement me"`.

## How it was checked

test.ml 36, test_20s.ml 34, student_test.ml 17: all pass.

Part of [CS496](../README.md).
