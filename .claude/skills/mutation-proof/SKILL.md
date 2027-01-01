---
name: mutation-proof
description: Check that a focused Haskell test detects a one-literal mutation and restore the source bytes exactly.
allowed-tools: Read, Grep, Glob, Bash
argument-hint: "<file> <old-literal> <new-literal> -- <test command...>"
---

# Mutation Proof

Use a small change that should break a real assertion. This example changes a one-off literal in this repository and runs its focused test:

```bash
bash .claude/skills/mutation-proof/scripts/mutate.sh src/domain/Reversi/Domain/Board.hs 'n > 20' 'n > 19' -- cabal test domain-test
```

The old literal must occur exactly once. The script restores the original bytes, including CRLF, before the baseline run. A mutated run must report a Cabal test-suite failure; compile errors or output without a test-suite result are inconclusive. `PROVEN` requires a test failure after mutation and a successful restored run. A successful mutated command is `NOT PROVEN`. A failed restored run is `BROKEN BASELINE`. All outcomes except `PROVEN` exit 1. An ambiguous literal exits 3 without editing the file.
