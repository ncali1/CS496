# REC with mutual recursion

## What was changed

- The environment type had been changed for groups of mutually recursive functions, but `extend_env_rec`, `apply_env` and the printer still used the old shape, so it did not compile, and `Letrec` only accepted one function. Implemented mutual recursion.

## How it was checked

12 tests pass (even/odd and others).

Part of [CS496](../README.md).
