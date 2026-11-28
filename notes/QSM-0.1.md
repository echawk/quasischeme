# QSM-0.1 — Fix CI: SBCL 2.6.10

- **Status:** in progress; full gates deferred at the human's request.
- **Branch:** `ticket/QSM-0.1-fix-ci-sbcl`
- **Date:** 2026-11-27

CI now downloads SBCL 2.6.10. The Linux archive SHA-256 is
`96e26b0be3aa6ca2a3f03dfd5fc117647fffb96790a9c235e8dcf27df2eba726`
(verified from the downloaded SourceForge archive). The ASDF file checks
the version and `FDEFN-MAKUNBOUND` before reading `src/core.lisp`.

Focused evidence on SBCL: syntax-case 17/17, R7RS 978/978, R5RS 189/189,
R6RS 8902 passed, continuations 45/45, interop 116/116, optimizer 11/11.
The ASDF definition reads on SBCL 2.6.10,
ECL 26.5.5, ABCL 1.9.2, and CCL. Runtime loads: SBCL passed; ECL fails
on `SB-EXT` in `src/numbers.lisp`; ABCL rejects `:SYNCHRONIZED` in
`src/core.lisp`; CCL rejects `:SYNCHRONIZED` and `:WEAKNESS` there.
Full `make test` and bootstrap check remain.
After the human pushes the reviewed change, check CI with
`gh run list --workflow=ci.yml --branch=main --limit=5`.

No north-star hook changed. The broader SBCL internals cleanup and host
suite coverage belong to QSM-0.7 and Milestone 3.
