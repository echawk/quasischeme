# Continuations

Continuations are **full and re-entrant** by default, for R5RS, R6RS and
R7RS alike. They come from *generalized stack inspection*: compiled code
stays ordinary direct-style Lisp, and a procedure that might be
captured in the middle of a call records, on the stack, what it would
need to resume. `--continuations=escape` on the command line (or
`qsx::*full-continuations*` false from Lisp) compiles escape-only
continuations instead. `(cond-expand (full-continuations ...))` tells
which a program is compiled with.

The implementation is src/continuations.lisp. Its tests are
tests/run-continuation-tests.lisp (45 of 45, prompts included), and the standards' suites
pass in full only with it: R5RS 189 of 189, R7RS 978 of 978, R6RS all
8902 (escape-only: 188, 977 and 8900).

Cost, measured on bench/ (ecraven's r7rs-benchmarks, October 2026): full
continuations take **5.0% more time than escape-only** as a geometric
mean of the 57 benchmarks (1.37× Chez's time against 1.30×). 39 of the
57 run within 5% of escape-only. The cost is in closure-heavy programs
(`lattice` 1.76×, `matrix` 1.75×, `conform` 1.70×, `quicksort` 1.66×).

This document first gives the idea in pictures, then shows what you
get, how a program is transformed (with
the transformation's real output), what makes it fast, what the runtime
does for Lisp code that calls Scheme, what is built on it, and what is
left.

## The idea, in pictures

This section is the overview. The rest of the document is the detail,
with the transformation's real output.

### The problem

Common Lisp has no first-class continuations. A continuation is "the
rest of the computation", and in a direct-style implementation that is
the Lisp control stack. The stack can't be copied or reinstated
portably: a `catch`/`throw` can only unwind it, never bring a piece of
it back. Scheme needs both: `(k v)` after the `call/cc` that made `k`
has returned must run the rest of that computation again, as often as
it is called.

We can't switch to CPS without giving up ordinary Lisp calls (see "How
we chose"). So the stack must be rebuilt by hand from saved
descriptions.

### The idea: procedures that can describe and re-enter themselves

Compile every procedure that may be on the stack during a capture so
that it can

1. **describe its frame**: which call it is waiting for, and the values
   it will need after that call returns (its live variables); and
2. **be re-entered in the middle**: called with "you are at call number
   *n*, here is the value that call returned, here are your variables",
   it continues as if the call had just returned.

A procedure with those two abilities is a **machine**. It is a state
machine: its states are the points just after each non-tail call that
might capture (the **sites**), plus its entry. A dispatch on entry
jumps to the right state.

The running example is a non-tail-recursive procedure that captures at
the bottom:

```scheme
(define saved #f)
(define (f n)
  (if (= n 0)
      (call/cc (lambda (k) (set! saved k) 0))
      (+ 1 (f (- n 1)))))
(f 2)            ; => 2
(saved 10)       ; => 12: f's two pending (+ 1 []) run again
```

`(f (- n 1))` is a site: `f` is a variable bound to a lambda that
reaches `call/cc`, so the call may capture. Simplified, `f` becomes the
machine below. (It is the shape of the real output in "A call that
might capture: a state machine", with the hoisted locals and the
`%ignorable` and cache details left out.)

```lisp
(defun f-machine (entry resumption n)      ; entry 0 = normal call
  (let ((tmp nil))
    (%machine entry ((1 . resume-1))       ; dispatch: entry -> label
      (go start)                           ; entry 0
     resume-1                              ; re-entered at site 1
      (%resume resumption 1                ; (value . frame)
        (setq n (%resumed 1))              ;   restore the live variable
        (setq tmp (%resumed 0)))           ;   the call's value
      (go after-1)
     start
      (if (not (= n 0)) (go else))
      (return (full-call/cc ...))          ; the call/cc
     else
      (setq tmp (%site (vector #'f-machine nil 1 1 n)   ; frame, then
                       (f (- n 1))))                    ; the call
     after-1
      (return (+ 1 tmp)))))
```

```
        entry 0                    entry 1 (resume at site 1)
           |                              |
           v                              v
        +-------+   n = frame[4]; tmp = value
        | start |                         |
        +-------+                         |
           | n = 0 ?                      |
     yes   |      \ no                    |
  (call/cc)|       v                      |
           |   +----------------+         |
           |   | site 1: (f (- n 1)) |    |
           |   | frame #(f-machine nil 1 1 n)
           |   +--------+-------+         |
           |            | returns value   |
           |            v                 v
           |        +--------- after-1 ----------+
           |        |   (return (+ 1 tmp))       |
           v        +----------------------------+
        (return ...)
```

Each site records, as it makes its call, a **frame**:

```
#( machine   promoted   site   n   live-variable ... )
     0          1         2     3        4 ...
```

`machine` is the function to re-enter, `promoted` is a cache slot
(`nil` until a capture copies the frame), `site` is the state number,
`n` is the machine's parameter count, and the live variables follow.
For site 1 of `f` the frame is `#(f-machine nil 1 1 n)`. Frames of the
run time's own constructs (a `dynamic-wind`, a `map` loop, a prompt)
are vectors of the same shape, with a keyword in slot 0 ("Frames for
Lisp code").

### Capture

Take `(f 2)`. Normal calls run at full speed. Each site makes its call
as an ordinary Lisp call, and, on the portable path, pushes its frame
on `*fstack*`, a list of frames in a special variable:

```
 Lisp control stack (grows down)                *fstack*  (innermost first)
 +-------------------------------+
 | base (a catch per top-level   |              (... :base)
 |       evaluation)             |
 +-------------------------------+
 | f-machine  n=2   at site 1    |   <------    #(f-machine nil 1 1 2)
 +-------------------------------+
 | f-machine  n=1   at site 1    |   <------    #(f-machine nil 1 1 1)
 +-------------------------------+
 | f-machine  n=0                |
 +-------------------------------+
 | full-call/cc                  |
 +-------------------------------+
```

`full-call/cc` calls `capture-frames`, which copies the frames from the
innermost out to the base (or to the first one an earlier capture
already copied) into a heap list, **innermost first**, and gives each
copy's `promoted` slot the list from it outward. `k` holds that list
and the current `dynamic-wind` list:

```
 k  -->  ( #(f-machine (...) 1 1 1)       ; innermost
           #(f-machine (...) 1 1 2)       ; outermost
           ... )                          ; up to the base
```

On SBCL's **stack-sites** path (arm64 and x86-64) nothing was pushed. The capture
walks the real stack instead, from its own frame outward by frame
pointer. A return address that has a site's mark after it identifies
the caller as a machine at that site. The mark says, for each live
value, which stack slot (or constant) holds it. The walk reads the
values and builds the same frame vectors. From here on the two paths
are one: the frames, and everything below, are identical.

### Resume

`(saved 10)` after `(f 2)` has returned is not a `throw` to a live
`catch`, so it **re-enters**. It throws to the base with a thunk, and
the base runs it. The thunk runs any needed `dynamic-wind` befores
and calls `rebuild-frames`, which takes the frames **outermost first**.
Each frame's machine is called again, at its site, with the value its
inner call will return. That value is computed by rebuilding the frames
inside it first:

```
 rebuild-frames  ( F2  F1 )  v=10      F2 = #(f-machine .. 1 1 2)  outer
                                       F1 = #(f-machine .. 1 1 1)  inner

 resume F2:  push F2; inner thunk = rebuild (F1)        <- not run yet
   resume F1:  push F1; inner thunk = return 10         <- the value
     returns 10
   (f-machine 1 10 F1) : n = 1, tmp = 10, (return (+ 1 tmp))  -> 11
 (f-machine 1 11 F2) : n = 2, tmp = 11, (return (+ 1 tmp))    -> 12
```

```
 rebuilt Lisp control stack
 +------------------------------+
 | base                         |
 | resume F2 (f-machine, n=2)   |   waiting for its inner thunk
 | resume F1 (f-machine, n=1)   |   waiting for its inner thunk
 | value 10                     |   innermost: just returns it
 +------------------------------+
```

The stack is the same shape as before, built by ordinary Lisp calls,
and the value flows out through the machines as it did the first time.
`k` keeps its frames, so it can be called again.

### Why machines, not CPS

- **No closure per call.** A CPS conversion, or the paper's per-site
  closures, makes one or two closures for every call. A site here makes
  none: the frame is a stack-allocated vector, and a resume point is a
  label in the machine.
- **Ordinary calls and returns.** A machine is one Lisp function that
  other Lisp code can call with ordinary arguments and that returns
  ordinary values. There is no continuation argument and no trampoline.
  `sort`, `mapcar` and CLOS methods call Scheme procedures directly
  (docs/interop.md).
- **Nothing to pay until it happens.** When no one captures, a site
  costs a stack-allocated vector and cons and one special binding; with
  stack sites, a few instructions. The work (copying frames, rebuilding
  the stack) happens only at a capture and a re-entry. Most calls
  aren't sites at all ("What makes it fast").
- **Compilable.** SBCL's compile time is superlinear in closures that
  share variables. One flat `tagbody` per procedure compiles well
  ("What makes it fast").

### Winders and prompts

`dynamic-wind` pushes a `:winder` frame and keeps the list of active
winders in `*winders*`. A continuation remembers its list. Invoking it
runs the afters of the winders it leaves (the `throw` does, through
`unwind-protect`) and, as frames are rebuilt, the befores of those it
enters. Winders both continuations share don't run.

A prompt (`call-with-prompt`, `reset`) is one more frame, `#(:prompt
promoted catch-tag handler winders)`. `abort-to-prompt` copies only the
frames from the abort out to the prompt, and throws to the prompt. The
copy is a *delimited* continuation. Calling it rebuilds those frames on
top of the caller's stack with the same `rebuild-frames`, with no
throw to a base. See "Delimited continuations".

### Two implementations

| | portable | stack sites |
|---|---|---|
| Lisps | any Common Lisp | SBCL on arm64 and x86-64 |
| a site | pushes its frame vector on `*fstack*` | records nothing; a mark after the call says where the values are |
| capture | copy `*fstack*` | walk the stack, read marks, build the same frames |
| resume | `rebuild-frames` | the same |

The portable path is the reference and **must stay**: it is what
Quasischeme on another Lisp uses, and what SBCL uses with
`QUASISCHEME_STACK_SITES=0` or `QUASISCHEME_FAST=0`, and for code that
SBCL's interpreter runs or sites with more than 18 live variables. Both
kinds of code can be mixed in one program ("Stack sites (SBCL on
arm64 and x86-64)").

## What you get

Backtracking, by re-entering continuations (with
`(import (scheme base) (scheme write))`):

```scheme
(define choice-points '())
(define (fail)
  (if (null? choice-points)
      (error "no more choices")
      (let ((back (car choice-points)))
        (set! choice-points (cdr choice-points))
        (back #f))))
(define (amb choices)
  (call/cc
   (lambda (return)
     (for-each (lambda (choice)
                 (call/cc (lambda (next)
                            (set! choice-points (cons next choice-points))
                            (return choice))))
               choices)
     (fail))))
(define (require ok) (unless ok (fail)))

(let* ((a (amb '(1 2 3 4 5 6 7 8 9 10 11 12 13)))
       (b (amb '(1 2 3 4 5 6 7 8 9 10 11 12 13)))
       (c (amb '(1 2 3 4 5 6 7 8 9 10 11 12 13))))
  (require (< a b))
  (require (= (* c c) (+ (* a a) (* b b))))
  (write (list a b c)))
```

prints `(3 4 5)`. With `--continuations=escape` it stops with
`continuation invoked after its extent ended (continuations are
escape-only)`. Each `next` is captured inside `for-each`, a loop written
in Lisp, and re-entered after `amb` has returned. That is the hard case,
and section "Frames for Lisp code" shows how it works.

`dynamic-wind` re-entry runs the before thunk again:

```scheme
(define k #f)
(define trace '())
(define (note x) (set! trace (cons x trace)))
(dynamic-wind
  (lambda () (note 'in))
  (lambda () (call/cc (lambda (c) (set! k c))) (note 'body))
  (lambda () (note 'out)))
(when (< (length trace) 6) (k 'again))
(write (reverse trace))          ; (in body out in body out)
```

Generators made with `call/cc` (SRFI 158's `make-coroutine-generator`
is one) re-enter the producer at each call. R6RS's `guard` re-raises in
the dynamic environment of the `raise` when no clause matches, by
re-entering the handler's continuation.

## How it works, by example

With full continuations on, every core form psyntax produces goes
through `cc-transform` before the translator (`host-eval` in
src/psyntax.lisp; the compiled-library cache does the same). The output
below is real: core Scheme from psyntax, the same after `cc-transform`,
then the Lisp the translator makes. Gensyms are shortened to `v1`, `v2`
and so on.

### 1. Most code is untouched

```scheme
(letrec ((fib (lambda (n)
                (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))))
  fib)
```

`cc-transform` returns its input unchanged, and the translator makes
what one would write by hand:

```lisp
(labels ((v1 (v3)
           (if (qs:scheme< v3 '2)
               v3
               (qs:scheme+ (v1 (qs:scheme- v3 '1))
                           (v1 (qs:scheme- v3 '2))))))
  #'v1)
```

The non-tail calls `(fib (- n 1))` can't reach `call/cc`: `fib` calls
only itself and primitives that call no procedure. The analysis in
"What makes it fast" finds that, so `fib` runs at the same speed in both
modes.

### 2. A call that might capture: a state machine

`f` is a parameter, so `(f (car l))` could call anything, including
something that captures:

```scheme
(lambda (f l)
  (let loop ((l l))
    (if (null? l) '() (cons (f (car l)) (loop (cdr l))))))
```

`loop` becomes a *machine*: one function whose body is a flat
`tagbody`, with a label after each call that may capture (a *site*):

```scheme
(lambda (v5 v6)
  (letrec ((v16                                   ; loop's machine
            (lambda (v17 v18 v12)                 ; entry, resumption, l
              ((lambda (v14 v15)                  ; the hoisted locals
                 (%machine v17 '((2 . %l5) (1 . %l4))
                   (%ignorable v18)
                   (%go '%entry)
                   '%l4                           ; resuming site 1:
                   (%resume v18 1
                     (set! v12 (%resumed 1))      ;   restore l from the frame
                     (set! v14 (%resumed 0)))     ;   the call's value
                   (%go '%l2)
                   '%l5                           ; resuming site 2
                   (%resume v18 1
                     (set! v14 (%resumed 1))
                     (set! v15 (%resumed 0)))
                   (%go '%l3)
                   '%entry
                   (if (null? v12) '#f (%go '%l1))
                   (%return '())
                   '%l1                           ; site 1: (f (car l))
                   (set! v14 (%site (vector v16 '() 1 1 v12)
                                    (v5 (car v12))))
                   '%l2                           ; site 2: (loop (cdr l))
                   (set! v15 (%site (vector v16 '() 2 1 v14)
                                    (v10 (cdr v12))))
                   '%l3
                   (%return (cons v14 v15))))
               '#f '#f)))
           (v10 (lambda (v12) (v16 0 '#f v12))))       ; loop itself
    (v10 v6)))
```

- `loop` (`v10`) is a small function that calls the machine with entry
  point 0. Normal calls start at `%entry` and run straight through.
- Each **site** is `(%site frame call)`. The frame is a vector:
  `#(machine promoted site-number parameter-count live-variable ...)`.
  At site 1 the only variable still needed after the call is `l`, and
  at site 2 it is the value of site 1. `%site` pushes the frame onto
  `*fstack*` (a special variable) for the extent of the call:

  ```lisp
  (defmacro %site (frame call)
    `(let ((f ,frame))
       (declare (dynamic-extent f))
       (with-pushed-frame (f) ,call)))
  ```

  `with-pushed-frame` conses the cell (`(cons f *fstack*)`, also
  `dynamic-extent`) and binds `*fstack*` to it around the call. The
  vector and the cons are stack-allocated, so the normal path conses
  nothing on the heap. A site's body is one call of a function, and it
  is made in line, with no closure. (`QUASISCHEME_SITE_CLOSURES=1`
  makes it a closure again, as any other body is.) `*fstack*` is
  proclaimed always bound, so its read doesn't check that.

  (In fact, `with-pushed-frame` binds `*fstack*` only while the binding
  stack is less than half used. SBCL's binding stack has a fixed size,
  about a megabyte, so binding alone would stop recursion at about
  57,000 nested calls. Deeper, the function and its arguments go to
  `call-with-assigned-fstack-apply` (`call-with-assigned-fstack` for a
  body that isn't one call), which assigns `*fstack*` and restores it
  with an `unwind-protect`. That needs only control stack, so a million
  nested calls work. It is out of line because an `unwind-protect` in a
  component makes SBCL compile all of the component's functions more
  slowly. The check is two loads and a compare; the r7rs benchmarks pay
  1-3% for it.)
- **Resuming** calls the machine with the site number and the pair of
  the value the call returned and the frame. `%machine`'s `case` jumps to that
  site's resume label (`%l4` for site 1), which restores the live
  variables from the frame and goes to the label after the call
  (`%l2`). From there the procedure continues as if the call had just
  returned.

#### Closures made in a machine

A stream's tail is a typical closure: it refers to its maker's variables
and calls something.

```scheme
(lambda (p stream)
  ... (cons (car stream) (lambda () (without p ((cdr stream))))) ...)
```

Compiled as above, making it allocated four objects besides the pair. A
machine's variables are assigned when a frame is resumed, and Lisp keeps
an assigned variable that a closure refers to in a cell on the heap: two
cells. And the closure's lambda has a site, so it was itself a small
function and a machine, which frames refer to: two closures over the
same variables. Two rules leave one (`over-copies`,
`captured-parameters`, src/continuations.lisp):

- A Scheme variable that nothing assigns keeps its value, so a closure
  made in a machine is closed over *copies* of those it refers to,
  `((lambda (p* stream*) (lambda () ...)) p stream)`, and no closure
  refers to what a resumption assigns. (A lambda that a primitive may be
  compiled in line with, or that is made on the stack, stays as it is.)
- The variables a machine would close over are its first *parameters*
  instead, if there are at most eight and a stack site still has room
  for them. They're in its frames where they're live, and the machine
  is a constant. Its name says how many there are (`%machine+2+...`), so
  that a backtrace leaves them out (`machine-own-arguments`).

Details of the real output:

- `'()` and `'#f` print as `common-lisp:nil` and `qs:false` in the real
  output; they are written the Scheme way above.

The translator turns the machine into one Lisp function: `labels` for
`v16`, `let` for the hoisted locals, and `%machine` expands to a
`block` around a `tagbody`.

#### Stack sites (SBCL on arm64 and x86-64)

The frame vector above is the portable implementation: plain Common
Lisp, what Quasischeme on another Lisp would use, and what SBCL uses
with `QUASISCHEME_STACK_SITES=0` or `QUASISCHEME_FAST=0`. Building it
copies values SBCL already keeps: a variable live across a call is in
a slot of the Lisp frame (its own, or the one its register is saved in)
for the whole call. With the VOP layer (src/sbcl-vops.lisp), a
site makes no frame. Before the call, `qs-stack-copy-n` copies the
machine, `nil` (its cache) and the live variables to TNs of their own.
After the call, `qs-site-mark-n` leaves in the code, behind a branch
over it, where each copy is during the call (this is arm64's; x86-64's
is below):

```
MOV/STR ...                 ; the copies (SBCL saves them across the call)
BLR  callee                 ; the call
...                         ; its result moved
B    over                   ; the mark: one instruction run
.dword magic, site, parameter-count, n, (kind, word) × n
over:
```

A copy is live across the call, so SBCL keeps it in a stack slot or
saves its register in one (on x86-64 it's told to use a slot from the
start: `qs-copies-on-stack`), and the mark records that slot (its
sc+offset; a constant is recorded as the code's constant or the
immediate). Copying matters: SBCL may keep a variable in a register it
doesn't save (an environment TN), or read it again after the call from
a closure or a value cell, and then the variable has no slot during the
call. A capture walks the frame pointers from its own frame out to the
base's (`*base-fp*`), or to the prompt's frame if it's delimited. For each frame it looks past the return address
into the caller for a branch over the magic word, with only moves
between (a call of one value has no branch; any other branch or call on
the way means the call wasn't a site's). A caller with a mark is a
machine at that site, and `sb-di::sub-access-debug-var-slot` reads its
values. The frame it makes is the portable one,
`#(machine promoted site n live ...)`, which `resume-frame` resumes
alike. The cache slot holds what `promoted` holds in a portable frame,
the copies a capture made, so a later capture shares them; it's written
into the Lisp frame, and each site's copy is `nil` again.

The run time's frames (winders, handlers, prompts, barriers, `:resume`
loops, a resumed machine's heap frame) are still pushed on `*fstack*`.
`current-frames` puts them in order with the stack's machines by
address, since an `*fstack*` cell is stack-allocated in its pusher's
frame. Code SBCL's interpreter runs (a form too big to compile) has
portable sites, and so does a site with more than 18 live variables.
Code compiled either way goes together: a capture walks the stack
whenever the marks exist.

On x86-64 (src/sbcl-vops-x86-64.lisp) the mark has another form,
because an instruction's length isn't known without decoding it, so the
walk can't step over the moves after a call. The call is followed at
once by an 8-byte NOP, whose displacement, ignored by the processor, is
the distance from the return address to the mark's data:

```
CALL callee
NOP  DWORD PTR [RAX+RAX+data-back]   ; 0F 1F 84 00, then 32 bits
back:
```

The data is with the function's constants, not among its instructions:
`save-lisp-and-die` finds the calls it must adjust, in the code it moves,
by disassembling each function from end to end, and data in between made
it miss some (a jump into nowhere, at the first call of a function in the
saved image). While assembling a call, the layer finds its mark by
following the VOPs after it, past moves and through blocks with one
successor, up to the next call or branch. The stack grows down there, so
"outside" is a higher address, and slots are at negative offsets.

A site costs a few instructions (a move and a store a value, and the
branch) where it cost about 45. quicksort, lattice and scheme retire
about 30% fewer instructions and take 18–24% fewer cycles, matrix 14%;
captures are faster too (ctak 5%), since nothing is pushed until one
happens.

### 3. `call/cc` used as an escape: a `catch`

```scheme
(lambda (l)
  (call/cc (lambda (k)
             (for-each (lambda (x) (if (negative? x) (k x))) l)
             #f)))
```

`k` is only ever called while the `call/cc` is still running: the lambda
that calls it is a procedure argument of `for-each`, which can't keep
it. So nothing needs capturing, and the transformation uses
`%escape-call/cc`, which is a Lisp `catch`:

```scheme
(lambda (v20)
  (%escape-call/cc
   (letrec ((v26 (lambda (v27 v28 v29 v22)
                   (%machine v27 '((1 . %l2))
                     ...
                     '%entry
                     (%site (vector v26 '() 1 1)
                            (%full-for-each (lambda (v24)
                                              (if (negative? v24) (v22 v24) ...))
                                            v20))
                     '%l1
                     (%return '#f)))))
     (lambda (v22) (v26 0 '#f '#f v22)))))
```

```lisp
;; simplified: the real one also answers a query for its identity
(defun escape-call/cc (f)
  (let* ((tag (heap-cons 'continuation nil))
         (frame (vector :escape nil tag)))
    (declare (dynamic-extent frame))
    (catch tag
      (with-frame (frame)
        (funcall f (lambda (&rest values) (throw tag (values-list values))))))))
```

(The real one throws the value itself when there's one, or `tag`, which
then holds the list; and it looks for the tag among SBCL's catch blocks
first, which costs less than the handler that turns a dead continuation's
`throw` into an error.)

The `for-each` call is still a site, because the lambda passed to it
calls `k`, which isn't a known-safe procedure. That lets a continuation
captured somewhere inside it still be re-entered. The `:escape` frame
re-establishes the `catch` if that happens, so `k` keeps working.

**A continuation that is only returned to needs none of this.** When the
call of `k` is the last thing the `call/cc` does, `(k x)` is `x`
(src/return-continuations.lisp, the first thing the transformation does):

```scheme
(call/cc (lambda (return)                   ; the call/cc goes away, and
  (let loop ((l l))                         ; the loop is just a loop
    (cond ((null? l) #f)
          ((p (car l)) (return (car l)))    ; -> (car l)
          (else (loop (cdr l)))))))
```

The loop's body counts as last because every call of the loop is. The
same goes for a procedure's parameter that is always its caller's own
continuation, and a small procedure that some callers pass theirs and
others another is copied for the first. `ctak` and `fibc` in bench/ are
made of these: `ctak` takes a quarter of Chez's time, where it took five
times it. Racket's `call-with-escape-continuation` (`let/ec`) is treated
alike.

### 4. A real capture, and boxing

```scheme
(lambda (f)
  (let ((saved #f))
    (+ 1 (call/cc (lambda (k) (set! saved k) (f k) 0)))))
```

Here `k` is stored and passed to an unknown procedure, so this is a real
`%full-call/cc`, at a site:

```scheme
(set! v33 '#f)
(set! v33 (list v33))                        ; saved, boxed
(set! v37 (%site (vector v42 '() 1 1)
                 (%full-call/cc
                   ... (rplaca v33 v35)      ; (set! saved k)
                       (%site (vector v38 '() 1 1) (v30 v35))   ; (f k)
                       ...)))
'%l1
(%return (+ '1 v37))
```

`saved` is assigned and is live across a site. A resumed frame would
otherwise hold a copy of its old value, so it is **boxed**: a cons that
the frame and everything else share, as Scheme's semantics require.
Variables that are never assigned, or are assigned only where no site
can run between the binding and the assignment (psyntax's `letrec*` for
internal definitions), stay unboxed.

### Capture and re-entry

`full-call/cc` (src/continuations.lisp) captures by copying the frames
on `*fstack*` from the innermost to the base:

```lisp
;; simplified (shared winders, the identity query)
(defun full-call/cc (f)
  (multiple-value-bind (frames rebuildable) (capture-frames)
    (let ((winders *winders*) (live (list t)) (tag (list 'continuation)))
      (flet ((k (&rest values)
               (cond ((car live) (throw tag (values-list values)))        ; still running: escape
                     ((and rebuildable *base-tag*)                         ; re-entry
                      (throw *base-tag* (lambda () (reenter frames winders values ...))))
                     (t (error 'continuation-not-reentrant)))))
        (unwind-protect (catch tag (funcall f #'k))
          (setf (car live) nil))))))
```

- **Capture** copies only frames that haven't been copied before. A
  frame's `promoted` slot remembers its heap copy, together with the
  copies of every frame outside it. What's outside a frame can't change
  while the frame is on the stack, so the next capture copies only the
  frames pushed since and shares the rest. Repeated captures, as in
  generators and `ctak`, pay only for the new frames.
- **Invoking `k` while its `call/cc` is still running** is a `throw`,
  as in escape-only mode.
- **Re-entry** throws to the **base**, a `catch` around each top-level
  evaluation (`call-with-continuation-base`), with a thunk. The base
  runs the thunk, which:
  - runs the before thunks of the `dynamic-wind`s the target
    continuation has and the current one doesn't (only the unshared
    ones; the throw already ran the unshared afters);
  - re-establishes the frames that do something around what's inside
    them (`extent-frame-p`: a `catch`, a winder, handlers, a prompt),
    outermost first;
  - continues the others, innermost first, one after another in a loop
    (`resume-frames`): each frame's machine is called with the site
    number and what the frame inside it returned, restores its live
    variables and jumps past the call. The ones that still wait are one
    item of `*fstack*`, so a re-entry costs the frames it goes on to, not
    all the continuation has, and they take no control stack. Each copied
    frame knows where the next extent outside it is, so the others aren't
    even looked at.

## What makes it fast

**The normal path does almost nothing.** A site is a stack-allocated
vector and cons, and one special binding of `*fstack*`. Measured on an
Apple M4, in loops of 10⁸ calls:

| | full | escape-only |
|---|---|---|
| a non-tail call of an unknown procedure (a site) | 5.4 ns | 3.0 ns |
| a non-tail call of a known procedure (not a site) | 1.1–1.3 ns | 1.3 ns |
| `call/cc` used as an escape | 21 ns | 15–18 ns |
| a generator's yield: capture and re-entry, twice | ~200 ns | (impossible) |

So a site costs about 2.4 ns, and most calls aren't sites.

**A program that can't capture has no sites.** A program run from a file
is one closed form: only the libraries it imports can call its procedures
or give it others. If the only `call/cc`s in it are escapes, and
everything it imports is R6RS's or R7RS's own or a library of which the
same is true (`never-captures-p`; the library cache keeps it with the
library), then no call can capture, whatever is called, and the program
is compiled as with `--continuations=escape`. In bench/, `matrix` and
`scheme`, which call closures they were given, take 25% and 15% less time.
A `guard` is a full `call/cc` (its re-raise goes back into the handler's
context), so a program with one isn't such a program.

**Most calls aren't sites.** Within a top-level form (a program's or a
library's body is one, its definitions a `letrec`), the transformation
finds the calls that can't reach `call/cc`:

- **Safe procedures** (`find-safe-procedures`). A variable bound once
  and for all to a lambda is *known*. A known procedure is *safe* if
  nothing it calls, in any position, can capture: only primitives that
  call no procedure, and other safe procedures. The analysis assumes
  every known procedure is safe and strikes out those that call
  something unsafe, until nothing changes. That gives the largest
  consistent set, which is correct: a cycle of procedures that call
  nothing else never reaches `call/cc`. Calls to safe procedures aren't
  sites, and a procedure that calls only safe procedures needs no
  machine (example 1).
- **Safe calls of calling primitives.** `map`, `for-each`, `apply`, the
  folds, sorts and searches call only the procedures passed to them. A
  call that passes only safe procedures (safe variables, primitives,
  lambdas with safe bodies) can't capture, isn't a site, and calls the
  plain primitive rather than its frame-aware version.
  `call-with-values` needs the frame-aware version only if its producer
  may capture.
- **Escape-only `call/cc`** (`escape-call/cc-p`): when `k` is only
  called, or passed to a parameter of a known procedure that does the
  same, or called from a lambda that can't outlive the call, it is a
  `catch` (example 3).
- **Raising an error** isn't a site: the handler of a non-continuable
  `raise` can't return to the raiser. (`raise-continuable` is a site.)
- **Tail calls** aren't sites. A procedure whose only possibly-capturing
  calls are tail calls needs no machine.

**SBCL had to be kept compiling it.** These problems came up while
making the R6RS test libraries and the larger benchmarks compile:

- The first prototype used CL's condition system, as the paper's .NET
  implementation used exceptions: a `handler-bind` around each site, and
  two closures per site (the call and the rest of the procedure). It
  worked, but SBCL's compile time is superlinear in closures that share
  variables. A function with 1000 closures over one variable took 162 s
  to compile, and 2000 exhausted a 4 GB heap. The state machines
  replaced the closures.
- A 3,294-site test procedure became one function with 1,789 hoisted
  locals, which SBCL's analyses couldn't handle either. Long sequences
  are cut into chunks of about 32 sites (`*chunk-sites*`,
  `chunk-sequences`), each a procedure of its own, closure-converted and
  compiled as its own component (`%lifted`, a `load-time-value`
  lambda).
- With `debug` ≥ 1 and ≥ `speed`, SBCL keeps each function's binding
  stack pointer live across the whole component (`insert-debug-catch`),
  so the register allocator's tables grow as functions × blocks.
  Full-mode code is compiled with `(sb-c::insert-debug-catch 0)`
  (`*full-policy*`).
- A resumed site's value and live variables all come from one call out
  of line (`%resume`, `resumed-values`). With an inline `svref` for each,
  compile time grew exponentially with the number of sites: a body of 20
  calls took 16 s. With a `notinline` one for each, as it was until
  December 2026, the frame was live across those calls, so SBCL stored it
  at every entry of the machine.
- A big program (bench/'s `compiler`, 11,000 lines) exhausted an 8 GB
  heap as one component. A top-level form bigger than
  `qsx::*letrec-definitions-limit*` has its definitions hoisted into
  top-level definitions (`hoist-definitions`, src/psyntax.lisp),
  compiled one by one.

With these, the R6RS `base` test library compiled in 0.84 s when it was
measured, against 1.05 s without the transformation, since chunking
also helps SBCL with long sequences.

### Code for resuming, compiled when it's needed

A machine's entries for its sites are most of what it costs to compile.
Each sets the variables live at its site and jumps into the middle of the
procedure, so every variable has as many definitions as sites, and they all
meet after each one. Few programs resume more than a handful of their
procedures.

So `%lazily` leaves them out. The machine it makes enters only at the start;
called with any other entry point, it calls a whole copy of itself, compiled
at that moment by `force-machine` from the source kept with it:

```lisp
(if (eql entry 0)
    body                                  ; no entries for sites
    (funcall (or copy (force-machine ...)) entry resumption free ...))
```

`free` are the variables the machine closes over, and `#'f` for a procedure
bound around it. Frames don't change: they name the machine that pushed
them, and the site numbers are the same in both. The frames that the copy
pushes name the copy.

`lazify-machines` picks the machines. The copy is given the closed-over
variables' values when a frame is resumed, so one that another procedure
assigns rules the machine out; the entries stay in it, as they all did
before. They also stay in the code of compiled libraries, where the source
would have to be stored: in Racket's that takes a third more room. The code
of files that Chez programs load has the source, packed (`pack-source`).

A body too long for one Lisp function is cut into chunks, each compiled on
its own (`%lifted`). A chunk waits for its first call in the same way.

With r7rs-benchmarks' `compiler` as a script of top-level definitions, all
of it is evaluated in 5.9 s, from 11.1 (2.7 with `--continuations=escape`).
Minlog, a proof assistant, loads in 22.7 s, from 65.9 (10.6), before the
next section's change.
`QUASISCHEME_LAZY_RESUMPTION=0` turns it off.

### Procedures, compiled when they're first called

Three fifths of the time Minlog's procedures take to compile goes into
those its load never calls. So the value of a top-level definition whose
right side is a lambda is an object that knows how to compile itself
(`pending-procedure`, `src/core.lisp`): a funcallable object, whose function
compiles the procedure and goes on in it. The object stays the procedure's
identity, for `eq?`. Once compiled, its function is the compiled one, and
so are the functions of the variables that hold it, so calls of a global
don't go through the object.

- `host-eval-lambda` (`src/psyntax.lisp`) does it for what psyntax asks to
  evaluate: definitions at the top level, and macro transformers. The core
  form is kept, and transformed when it's needed.
- `eval-transformed` does it for the definitions of a library body too big
  to be one form. It also assigns constants without compiling anything: a
  library sets several variables for each of its exports.
- A guarded definition (above) compares its variable's value with itself:
  with the object, which `with-identity` puts in its code.
- What asks for a procedure's lambda list or name gets the compiled one from
  `compiled-procedure`.

It isn't done in a file being compiled, in Racket and Guile modes, which
have caches of their own, or while the program is built: each process would
compile the image's procedures again. `QUASISCHEME_LAZY_PROCEDURES=0` turns
it off. ECL has it off too, as its evaluator makes bytecode.

## Frames for Lisp code

Lisp code that calls Scheme procedures pushes frames of its own, so
that a continuation captured inside can be re-entered through it. Each
frame is a vector whose first element says what it is:

| frame | pushed by | rebuilding it |
|---|---|---|
| `#(:winder promoted (before . after))` | `dynamic-wind` | re-establishes the extent (the before already ran) |
| `#(:handler promoted (handler . outer))` | `with-exception-handler` | reinstalls the handler |
| `#(:handlers promoted handlers)`, `#(:k promoted k)` | a handler that `raise` calls | the outer handlers, and what `raise` does when the handler returns |
| `#(:extent promoted establish)` | `parameterize` | calls ESTABLISH again around the rest |
| `#(:resume promoted function state ...)` | `map`, `for-each`, `vector-map`, `vector-for-each`, `string-map`, `string-for-each`, the forms of a top-level `begin` | `(function value state ...)` goes on with the loop |
| `#(:escape promoted tag)` | an escape-only `call/cc` | re-establishes the `catch` |
| `#(:k promoted k)` | `call-with-values` | calls K with the values |
| `#(:barrier promoted name)` | other primitives that call procedures (the sorts, R6RS's folds and searches, `force`, `call-with-port`, the string-port procedures) and the Lisp bridge | an error: re-entering through it would resume as if the primitive had returned at once |

`map`'s loop shows the pattern. Each call of `f` is made in a frame
holding the loop's state, and rebuilding the frame calls
`map1-continue`, which goes on from that element:

```lisp
(defun map1-loop (f list acc captured)
  (loop
    (when (atom list) (return (if captured (reverse acc) (nreverse acc))))
    (let ((x (car list)) (promoted nil))
      (push (let ((frame (vector :resume nil 'map1-continue f list acc)))
              (declare (dynamic-extent frame))
              (multiple-value-prog1 (with-frame (frame) (funcall f x))
                (setq promoted (svref frame 1))))
            acc)
      (when promoted (setq captured t)))
    (setq list (cdr list))))

(defun map1-continue (value f list acc)
  (map1-loop f (cdr list) (cons value acc) t))
```

`map` reverses its result destructively only if nothing was captured
during the loop. Re-entering a captured continuation must not change a
list an earlier return already returned (R7RS 6.10).

Re-entry runs the afters and befores only of the `dynamic-wind`s that
the current and target continuations don't share. `eval` and `load`
called from a running program don't start a base of their own, so
continuations captured in the evaluated code include the frames outside
it.

## Built on it

- **SRFI 158**: `make-coroutine-generator`, and so
  `make-for-each-generator`, is the sample implementation's, re-entering
  the producer at each call. With `--continuations=escape` it runs the
  producer to completion on the first call and buffers the values.
- **SRFI 226** (control features: prompts, composable continuations,
  continuation marks, its own threads): Marc Nieper-Wißkirchen's sample
  implementation, written on `call/cc` and `dynamic-wind`. It needs to
  tell when two continuations are the same (a call in tail position):
  a continuation answers a private query with its identity
  (`continuation=` in src/continuations.lisp). Its procedures replace
  the standard `call/cc`, `dynamic-wind` and `parameterize`; code that
  uses the standard ones doesn't see its prompts or marks.
- **SRFI 248** (minimal delimited continuations): written on full
  continuations here (src/srfi/248.sld).
- **R6RS `guard`** re-raises in the dynamic environment of the `raise`
  (`%guard-reraise`). Escape-only, it re-raises from the guard's own
  context instead, which is one of the two R6RS tests that mode fails
  (the other re-enters a `dynamic-wind`). Its exit to the clauses is an
  escape (`%escape-call/cc`), whose catch a re-entered body
  re-establishes: entering a guard copies no frames, which in a deep
  stack cost a copy of it per guard.

## Delimited continuations

Guile builds its exceptions, `catch`/`throw` and much of `(ice-9
control)` on prompts, and Racket builds nearly everything on them. So
they are native here, on the same frames as `call/cc`, rather than a
library on top of it. `(quasischeme control)` (src/control.sls) has
Guile's interface:

```scheme
(import (rnrs) (quasischeme control))

(call-with-prompt 'foo
  (lambda () (+ 1 (abort-to-prompt 'foo 41)))
  (lambda (k v) (+ v 1)))                       ; => 42

(define k (call-with-prompt 'foo
            (lambda () (+ 34 (abort-to-prompt 'foo)))
            (lambda (k) k)))
(list (k 10) (k 20))                            ; => (44 54), k is reusable

(reset (+ 1 (shift k (k (k 10)))))             ; => 12
(let/ec out (+ 1 (out 99)))                     ; => 99
```

plus `make-prompt-tag`, `default-prompt-tag`, Guile's `%`, `shift*`,
`reset*`, `call-with-escape-continuation` and `call/ec`.

**How.** A prompt is one more kind of frame, `#(:prompt promoted
catch-tag handler winders)`, pushed by `call-with-prompt` around a
`catch` (src/continuations.lisp, "Delimited continuations"):

```lisp
(defun call-with-prompt (tag thunk handler)
  (let ((frame (vector :prompt nil (heap-cons 'prompt tag) handler *winders*)))
    (declare (dynamic-extent frame))
    (prompt-extent frame thunk)))

(defun prompt-extent (frame thunk)
  (let ((abort (catch (svref frame 2)
                 (return-from prompt-extent (with-frame (frame) (funcall thunk))))))
    (apply (svref frame 3) abort)))
```

`abort-to-prompt` walks `*fstack*` to the innermost prompt with its tag,
copies the frames above it (the continuation *up to* the prompt, not
including it, as Guile's is), and throws to the prompt's `catch` with
the continuation and the values. The throw runs the afters of the
`dynamic-wind`s it leaves, through their `unwind-protect`s.

```lisp
(let* ((frames (loop for frame in *fstack*
                     until (eq frame prompt)
                     collect (fresh-frame frame)))
       (winders (ldiff *winders* (svref prompt 4))))
  (flet ((k (&rest values) (compose-continuation frames winders values)))
    (throw (svref prompt 2) (cons #'k values))))
```

Calling the continuation **composes** it with the caller's: it runs the
befores of the `dynamic-wind`s it holds, then rebuilds its frames on
top of the current stack with `rebuild-frames`, the same function a
full continuation's re-entry uses, and returns what the outermost of
them returns. There is no throw to a base: the frames outside are
simply the caller's. Each call rebuilds from fresh copies, so a
continuation can be called any number of times.

Every Scheme frame between an abort and its prompt is in the copy,
because a call to `abort-to-prompt` is a site like a call to `call/cc`
(it's in `*calling-primitives*`). For the same reason, with
`--continuations=escape` an abort works, but calling its continuation
is an error. Escape-only code pushes no frames, so there is nothing to
rebuild.

tests/run-continuation-tests.lisp covers a tree-walking generator
built from `shift`/`reset`, `dynamic-wind` through an abort and a
re-entry, which logs `(in out in body out)`, nested tags, and a loop of
100 000 compositions in constant stack.

## Limits

- **Re-entering through Lisp code is an error**, not a silent wrong
  answer. A barrier frame stands for any Lisp code between the capture
  and the base: a sort's comparison procedure, R6RS's `fold-left`, and
  any Scheme procedure handed to Lisp through the bridge (`lisp-facing`
  in src/interop.lisp, which covers every procedure passed to a
  `(cl ...)` function). Escaping through such code works.
- **A Scheme procedure called from Lisp outside any base** (a callback
  from Lisp code, not from a running Scheme program): continuations
  captured inside it can escape but not be re-entered. There is no base
  to rebuild the Lisp caller from.
- **Code compiled without the transformation** isn't recorded in
  captured continuations: its calls into transformed code are sites,
  but its own frames aren't there to rebuild. Booting compiles
  psyntax's image and the standard libraries escape-only, but those
  libraries are re-exports and syntax with almost no Scheme procedures
  of their own, and psyntax runs at expansion time. Otherwise it takes
  a program that mixes the modes on purpose: the compiled-library
  cache keeps the two modes' code apart. One exception is a top-level
  form too big for SBCL to compile once transformed: past
  `*cc-transform-limit*` conses (175,000) it is compiled as it is. The
  transformation multiplies a procedure's size, and SBCL on arm64 can't
  compile a code object much past a megabyte. Only Guile's compiler
  passes (peval, the effects analysis) are that big.
- **Threads**: frames are per thread (`*fstack*` is bound per base).
  Invoking a continuation in a thread other than the one that captured
  it is undefined.
- **Rebuilding is O(depth) per re-entry**, and recursive: it nests a
  Lisp call per frame.

## Further work

- **More frame-aware primitives** in place of barriers, as `:resume`
  loops: R6RS's `fold-left`, `fold-right`, `find`, `filter`,
  `partition`, `exists`, `for-all`, `remp`, `memp`, `assp`; the sorts (a
  merge sort can keep its state in frames); `force`; `call-with-port`
  and the string-port procedures (an `:extent`-like frame).
- **Safety across libraries**: calls to procedures imported from
  another library are unknown, and so are sites. Each exported
  procedure's safety could be recorded with the library (the
  compiled-library cache stores its export environment already) and
  trusted for bindings that can't be assigned. (Procedures that can't
  capture whatever they're given are, and whole libraries: above.)
- **Calls of procedure parameters** (`(f x)` with `f` a parameter) are
  sites even when every caller passes a safe procedure. Specializing,
  or a flag on safe closures checked at run time, could help.
- **Cheaper portable frame pushes**: a per-thread frame stack (a vector
  and a fill pointer) instead of a special binding per site; the
  non-local exits inside Scheme (a base, an escape's `catch`, `guard`)
  would restore the pointer. (SBCL on arm64 and x86-64 pushes nothing:
  "Stack sites".)
- **Fewer hoisted locals**: only variables live across a label need to
  be hoisted; others could stay `let`-bound. (Closures no longer make
  them value cells: "Closures made in a machine". The procedures of a
  `letrec` in a machine's body still do.)
- **`call/cc`'s procedure called in tail position**: a `catch` and an
  `unwind-protect` are around it, so threads that each start the next
  inside their own `call/cc` nest, and a loop that goes round through one
  deepens the stack (a continuation only returned to is no `call/cc` any
  more, so such loops are fine).
- **Continuation marks** on the same frames, as prompts now are
  ("Delimited continuations"): a mark would be a slot in a frame.
  Racket (docs/racket.md) needs them; SRFI 226's sample implementation
  could then use the native prompts and marks instead of its own, built
  on `call/cc`.
- **One dynamic environment**, as Racket and SRFI 226 keep: winders,
  handlers, the parameterization and marks in one value a continuation
  captures. That would make capturing it O(1). `parameterize` still
  assigns each parameter's one global value, which is wrong across
  threads (ROADMAP.md, section 4).

## How we chose

Before implementing anything, there were four candidates:

1. **Whole-program CPS conversion** (Danvy and Filinski's one-pass
   transformation). It's simple, and `call/cc` becomes trivial. But
   every Scheme procedure would take an extra continuation argument, so
   passing a Scheme `lambda` to `sort`, `mapcar` or a CLOS method would
   need an adapter. Every call would be a tail call, needing a
   trampoline, since CL doesn't guarantee tail calls. Published
   CPS-to-host figures are 2–5× on call-heavy code.
2. **Generalized stack inspection** (Pettyjohn, Clements, Marshall,
   Krishnamurthi and Felleisen, ICFP 2005). Code stays direct style, a
   capture records the stack as it unwinds, and re-entry rebuilds it.
3. **One-shot continuations from threads** (Kumar, Bruggeman and
   Dybvig, 1998): enough for generators and coroutines, but not for
   multi-shot uses like `amb`.
4. **Delimited control locally** (CPS only inside a `reset`, as
   cl-cont does): pay-as-you-go, but not `call/cc`.

We chose 2. It keeps Scheme procedures ordinary Lisp functions, which
is what docs/interop.md depends on, and code that never captures pays
little. Its mechanism, frames on a stack, is also where continuation
marks and prompts can go later.

Two things changed from the paper. Frames live on an explicit stack
(`*fstack*`) that is pushed on the way in, rather than recorded by
handlers while unwinding. Procedures became state machines rather than
closures. Both were forced by SBCL's compile times (see "What makes it
fast").

Full continuations started as an opt-in mode. They became the default
once three conditions were met:
- re-entering through Lisp code was an error rather than a wrong answer;
- dynamic state (winders, handlers, parameterizations) was captured and
  re-established;
- ordinary code ran within about 10–15% of escape-only.

They cost 7.7% then, and 5.0% after the October 2026 speed pass. Booting
(psyntax's image, the standard libraries) and rebuilding psyntax still
run escape-only.
