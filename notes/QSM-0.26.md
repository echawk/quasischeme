# QSM-0.26 — Library bodies that grow

- **Status:** done
- **Branch:** `ticket/QSM-0.26-one-form-libraries`
- **Builder:** Claude
- **Date:** 2026-12-23

CI's run of the SRFI libraries, uncached, exhausted its new 1 GB heap
(QSM-0.25), where the same command had passed here. The cause was `(srfi
226)`: its body, 24,000 conses once opened, is under
`*letrec-definitions-limit*`, so it stayed one form, and the
transformation for full continuations saves its variables at each call
that may capture, which made it 128,000. SBCL compiled that as one
function, in 7 s and about 450 MB; whether a collection in the middle of
it fitted depended on when it came, since a collection copies what's live.

`transform-top-level` transforms such a form again with its definitions
hoisted: past 50,000 conses and three times its size. The library then
loads in 5.4 s, not 12, and all 412 load in 800 MB.

None of r7rs-benchmarks' 58 programs meets the condition, so their code is
the same as before.
