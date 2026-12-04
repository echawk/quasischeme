# QSM-0.9 — Pipeline and IR document

- **Status:** review
- **Branch:** `ticket/QSM-0.9-pipeline-ir`
- **Builder:** Codex
- **Date:** 2026-12-04

## What changed

The pipeline guide follows the report, Chez, Guile and Racket front ends
through their lowering and execution paths. It covers the Guile VM's direct
bytecode execution and its separate Lisp region compiler. The README and
agent guide link to it.

## Acceptance criteria

| Criterion | Evidence |
|---|---|
| Every front end through to Lisp | The guide's front-end table follows the R1RS–R7RS and IEEE modes, Chez, Guile source and bytecode, and Racket. |
| Representations, producers and consumers | The IR table links to the implementing source lines. |
| Trace of one program | The guide shows optimizer output and emitted Lisp from the rebuilt CLI, confirms the REPL's `,lisp` output, and includes the compiled program's output `7`. The [trace probe](QSM-0.9/trace.lisp) prints the reader, expander, optimizer, continuation and translator forms. |
| Discoverability | README and AGENTS link to the guide. |

## Verification and environment

```sh
scripts/cap 230 scripts/check.sh --quick
scripts/cap 370 make -C contrib/cli
```

SBCL 2.6.10 on arm64 macOS passed syntax-case 17/17, R7RS 978/978, R5RS
189/189, continuations 45/45 and interop 116/116. The trace commands and
scratch cache exports are in [the guide](../docs/pipeline.md).
The dedicated trace probe reported `COMPILED FUNCTION T` before printing
`7`. The compiler implementation and generated artifacts were unchanged.

## Roadmap and follow-ups

The guide is the prerequisite for QSM-0.10. It describes the existing
pipeline and leaves the core language specification to that ticket.
