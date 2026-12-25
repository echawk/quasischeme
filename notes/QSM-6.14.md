# QSM-6.14: Guile 3.0.9's srfi-1, and `simplex`'s slowdown

- **Status:** done
- **Builder:** Claude

- `(srfi srfi-1)` in Guile 3.0.9 and before has a half in C, whose
  procedures were unbound here: `length+`, `concatenate`, `append-reverse`,
  `count`, `partition!`, `remove!`, `delete-duplicates`, `lset-difference!`
  and the `!` ones. They're an extension now (`scm_init_srfi_1`,
  `src/guile/primitives.lisp`). 23 calls, errors included, print what Guile
  3.0.9 prints.
- `simplex` in Guile mode went from 5.1 s to 6 with QSM-0.48, which let its
  loops have fixnum versions. With them the procedure is 4,431 conses, past
  `*self-call-size-limit*`, 4,000, so that it was compiled as a state
  machine only. The limit is 8,000.
