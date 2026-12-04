# Review: QSM-0.9 — Pipeline and IR document

- **Verdict:** approve
- **Reviewer:** Codex
- **Date:** 2026-12-04
- **Commit reviewed:** `9ff08c2`

## Verification

Built the CLI in a fresh clone and ran the guide's `--emit-lisp`,
`,lisp`, `,asm` and Lisp probe commands. The optimizer trace
shows the constant fold from `(+ 2 4)` to `6`. The emitted forms
contain the expected machine site. The probe shows the expanded
form, continuation form, translator node tree and compiled function.
The CLI and REPL both print `7`.

The same program printed `7` with optimizer level 0 and with escape-only
continuations. An R4RS version using `call-with-current-continuation`
also printed `7`. A malformed R7RS `(if)` failed at expansion with
a nonzero status and a syntax diagnostic.

The quick check on SBCL 2.6.10 passed syntax-case 17/17, R7RS 978/978,
R5RS 189/189, continuations 45/45 and interop 116/116.

## Checklist

- [x] Verified each front-end route, all 67 source anchors and both inbound links.
- [x] Reproduced each trace stage and exercised an expansion error.
- [x] Verified the example under different compiler settings and in R4RS.
- [x] Confirmed the diff is limited to documentation and the diagnostic probe.
- [x] Verified the compiler interfaces, shared runtime and generated artifacts were unchanged.

## Roadmap amendments

Section 3.1 now links to the guide.
