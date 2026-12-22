# The core language

Every front end lowers to one language, core Scheme, and one back end
reads it (docs/pipeline.md). The user's note `ideas.md` asked for this
document: "it is *essentially* r4rs - should note this somewhere
explicitly" (quoted in docs/harness/roadmap.md, the QSM-0.10 row of
Milestone 0). It is: the essential expressions of R4RS, with every
derived form expanded, plus multiple values, `letrec` checks and a way to
name a primitive. It is an S-expression language of ordinary conses,
symbols and data, not a set of structures.

This describes the forms that enter the back end at `qsx:host-eval`
([src/psyntax.lisp:932](../src/psyntax.lisp#L932)) and at its three
siblings, which translate a form without running it: compiled programs
and Guile modules ([src/compiled-files.lisp:47](../src/compiled-files.lisp#L47)),
cached libraries ([src/library-cache.lisp:401](../src/library-cache.lisp#L401)),
and Guile's interpreted `eval` ([src/guile/boot.lisp:366](../src/guile/boot.lisp#L366)).
The validator, [src/check-core.lisp](../src/check-core.lisp), checks it:
see "The validator", below. Citations are of the tree of 2026-12-22.

## Grammar

```text
top-level  ::= (begin top-level ...)
             | (define variable expression)
             | expression

expression ::= variable
             | constant
             | (quote datum)
             | (primitive variable)
             | (if expression expression expression)
             | (begin expression expression ...)
             | (set! variable expression)
             | (lambda formals expression)
             | (letrec ((variable expression) ...) expression)
             | (expression expression ...)

formals    ::= () | variable | (variable ... ) | (variable variable ... . variable)
constant   ::= number | string | character | boolean | vector
datum      ::= any object
```

The keywords are the eight Scheme symbols `quote`, `primitive`, `if`,
`begin`, `set!`, `lambda`, `letrec` and `define`. Nothing else is one.

## Forms

| Form | Meaning | Made by |
|---|---|---|
| `x` | The value of the innermost variable `x`: a lexical, or a global of the host environment `*HOST*`. An unbound global is an error when the reference runs. | All |
| `12`, `"s"`, `#\a`, `#t` | Itself. Front ends quote nearly everything. Guile and Racket leave bare the small integers of their own argument-count tests. | [Guile](../src/guile/compile.lisp#L775), [Racket](../src/racket/linklet/compiler.lisp#L283) |
| `(quote d)` | `d` itself, not a copy. `d` may be circular (R7RS 2.4) or any host object: a syntax object, a Guile variable site, a Racket path. No pass looks inside but for a name marker (below). | All |
| `(primitive x)` | The host global `x`, whatever the program calls `x`. See "Primitives". | [psyntax](../vendor/psyntax/psyntax/builders.ss#L106) |
| `(if t a b)` | `b` if `t`'s value is `#f`, else `a`. `()` is true. | All |
| `(begin e ... z)` | Each in turn. The value is `z`'s, in tail position. | All |
| `(set! x e)` | Assigns the lexical or global `x`. The value is unspecified. | All |
| `(lambda f e)` | A procedure, which is a Lisp function. A rest parameter gets the remaining arguments as a list. A wrong number of arguments is an error. `e` is in tail position. | All |
| `(letrec ((v e) ...) z)` | Binds each `v`, evaluates each `e` with all of them in scope, then `z`. See "letrec". | [psyntax](../vendor/psyntax/psyntax/builders.ss#L126), [Racket](../src/racket/linklet/compiler.lisp#L385) |
| `(f a ...)` | Calls `f`'s value. The parts are evaluated left to right. | All |
| `(define x e)` | Gives the host global `x` a value. Top level only. | [psyntax's libraries](../vendor/psyntax/psyntax/builders.ss#L30), [Guile's big forms](../src/guile/boot.lisp#L376) |

Two things the table leaves to say:

- **Left to right is a promise.** Racket requires it and its compiler
  emits plain calls, so the back end can't reorder operands. The
  continuation transform keeps the order when it splits a call
  ([operands](../src/continuations.lisp#L2715)).
- **A top-level `begin` is a sequence of forms**, each compiled and run
  before the next ([host-eval-1](../src/psyntax.lisp#L1103)). It may be
  empty: that is what psyntax makes of a form that only defines syntax.
  An empty `begin` elsewhere is an error.

## Well-formed

Beyond the grammar, a form must keep these rules. Each is one that some
pass relies on without checking.

1. **A `lambda` or `letrec` body is one expression.** The continuation
   transform keeps the first only
   ([transform-lambda-1](../src/continuations.lisp#L2539)). With
   `QUASISCHEME_OPTIMIZE=0`, `((lambda (x) (call-with-current-continuation
   (lambda (k) (k '1))) (display x) (cons x x)) '3)` returns `1`, not
   `(3 . 3)`. At level 2, cp0 happens to make the body a `begin` first.
2. **An `if` has both branches.** The transform reads a missing one as
   `()`, which the translator then refuses
   ([flat-if](../src/continuations.lisp#L2647)).
3. **A variable is bound at most once in a top-level form**, and is
   referred to only inside the form that binds it. Every front end
   renames its variables apart. The passes keep what they know of a
   variable in tables by name for the whole form, and the optimizer gives
   up on a form that breaks this
   ([optimize-core](../src/cp0.lisp#L797)).
4. **No variable is bound with the name of a primitive or a keyword.**
   `(lambda (map) (map '1))` is compiled as a call of the host's `map`
   ([replacement](../src/continuations.lisp#L2265)). This is what lets a
   plain `x` stand for a primitive.
5. **No primitive is assigned.** The optimizer folds calls of some and the
   translator open-codes many, whatever the global holds. Those the host
   shares with the runtime are the runtime's own: after
   `(set! car cdr)` the expander itself fails.
6. **`define` is at top level**, reached only through `begin`s.
7. **A variable is a Scheme symbol**: one of the package `SCHEME`, or one
   of no package that `make-lexical` made
   ([src/psyntax.lisp:47](../src/psyntax.lisp#L47)), which a compiler uses
   so that names can be collected. The second kind is always a lexical, or
   defined in the same top-level form.
8. **Code is a finite tree.** Every form is a proper list, and none
   contains itself. Only quoted data may be circular.

A call of a constant, `('5 '6)`, and a call with the wrong number of
arguments are well-formed. They are errors when they run.

The forms the optimizer returns keep the same rules, so its output is
core as well. Its marks are calls of primitives named `%cp-...`
([src/cptypes.lisp:29](../src/cptypes.lisp#L29),
[src/cpdx.lisp:14](../src/cpdx.lisp#L14)). The continuation transform's
output is not core: it has Lisp macros such as `%machine` and `%site`
(docs/continuations.md).

## letrec

`letrec` has R6RS's restriction (11.4.6): it must be possible to evaluate
each `e` without referring to or assigning any `v`. A violation is an
error, detected as it runs.

- An `e` that is a `lambda`, a constant or another variable runs nothing,
  and needs no check. A `letrec` of only lambdas, none assigned, becomes
  a Lisp `labels`, whose calls are direct.
- Otherwise the back end adds the checks itself, before any other pass
  ([letrec-checks](../src/psyntax.lisp#L419)): a flag set when the
  variables are defined, and `(%letrec-check flag value 'v)` at a
  reference that might come sooner. `%letrec-check` is an ordinary host
  procedure ([src/psyntax.lisp:126](../src/psyntax.lisp#L126)). Racket
  replaces it to raise Racket's error.
- The inits run in order, each assigned before the next runs.
  Guile's `letrec`, whose inits must all run before any is assigned, is
  compiled with temporaries instead
  ([compile-letrec](../src/guile/compile.lisp#L544)).

There is **no `letrec*`**. A body of definitions, R6RS's `letrec*`, is
written as a call:

```scheme
((lambda (f x) (begin (set! f (lambda (n) ...)) (set! x (f 1)) body))
 '%letrec*-undefined '%letrec*-undefined)
```

A `lambda` called at once with every argument the placeholder
`'%letrec*-undefined`, whose body is a sequence that assigns its
variables, is a `letrec*`. The back end checks references that might
come before an assignment, as above, and then binds the variables
assigned once, to a `lambda`, with a `letrec`
([letrec-checks](../src/psyntax.lisp#L419), [definitions-as-letrec](../src/psyntax.lisp#L626)). So a
reference to such a variable before its assignment is an error.

**With `'#f` in place of the placeholder it is a program's own `let`**,
and a variable read before it is set is `#f`. When the same analysis
finds that no variable can be read so, the two mean the same, and the
form is compiled as the `letrec*` is. Until 2026-12-22 psyntax used
`'#f` for both, and `(let ((x #f)) (display x) (set! x 1) x)` raised
"attempt to reference undefined variable x" (QSM-0.17).

Front ends that check for themselves pass a private "unassigned" object
in place of `'#f`: Guile, with `%guile-assigned` at each early reference
([src/guile/compile.lisp:443](../src/guile/compile.lisp#L443)), and
Racket for a linklet's definitions
([src/racket/linklet/compiler.lisp:864](../src/racket/linklet/compiler.lisp#L864)).

## Primitives

A primitive is a global of `*HOST*` that a front end or the runtime
defines, such as `car`, `%letrec-check`, `racket:hash-ref` or
`%guile-ref`. There are two ways to refer to one:

- `x`, plain. Rule 4 makes it safe. Guile and Racket emit only this.
- `(primitive x)`, psyntax's own notation. `r7rs:expand` and `r6rs:expand`
  return it. Psyntax rewrites it to `x` before it calls `host-eval`
  ([expanded->core](../vendor/psyntax/psyntax/internal.ss#L96)), and
  `open-primitives` ([src/psyntax.lisp:234](../src/psyntax.lisp#L234))
  rewrites what comes another way.

The two mean the same. `open-primitives` has a defect here: it leaves
`(primitive assv)` and `(primitive for-each)` as they are
([src/psyntax.lisp:151](../src/psyntax.lisp#L151)), and the translator,
which has no such form, compiles a call of a function named `primitive`,
which doesn't exist (notes/QSM-0.10.md).

`((primitive void))` is the unspecified value.

## What the front ends lower

These are not core. A back end needs no support for them.

| Source | Core | Where |
|---|---|---|
| Internal definitions, `letrec*`, `letrec-values` | the `letrec*` call above | [psyntax](../vendor/psyntax/psyntax/builders.ss#L129), [Guile](../src/guile/compile.lisp#L544), [Racket](../src/racket/linklet/compiler.lisp#L385) |
| `case-lambda` | a `lambda` of one rest list that tests its length, then `apply`s a clause's `lambda` to it. Guile's `lambda*` and Racket's arity are data beside it: `(%guile-with-meta lambda 'props)`, `(racket:with-arity 'mask lambda)`. | [psyntax](../vendor/psyntax/psyntax/builders.ss#L62), [Guile](../src/guile/compile.lisp#L716), [Racket](../src/racket/linklet/compiler.lisp#L283) |
| `let`, and the temporaries of `or`, `case` and others | `((lambda (v ...) e) a ...)` | all |
| Multiple values | calls of `values` and `call-with-values` | [Guile](../src/guile/compile.lisp#L507), [Racket](../src/racket/linklet/compiler.lisp#L385) |
| Continuations and prompts | calls of `call-with-current-continuation`, `call-with-prompt` and so on, with thunks | [Guile](../src/guile/compile.lisp#L511) |
| Continuation marks | a call with a thunk: `(racket:call-with-mark k v (lambda () e))`, Chez's `chez:call-with-mark` | [Racket](../src/racket/linklet/compiler.lisp#L603), [Chez](../src/chez/chezscheme.scm#L650) |
| Guile's module variables | `(%guile-ref 'site)`, `(%guile-set! 'site e)`, `(%guile-define! 'module 'name e)` | [compile-tree-il](../src/guile/compile.lisp#L427) |
| Racket's imports and exports | parameters of the linklet's one `lambda`, holding variable objects: `(racket:variable-ref v)`, `(racket:variable-set! v e)` | [lower](../src/racket/linklet/compiler.lisp#L864) |
| A procedure's name | a quoted marker first in its body: `(lambda (n) (begin '(:procedure-name . fact) e))`, or `:racket-name`, `:scheme-name`. It does nothing but name the machine or function. | [Guile](../src/guile/compile.lisp#L674), [Racket](../src/racket/linklet/compiler.lisp#L356) |

The optimizer knows the names `letrec*` and `case-lambda`
([cp-keyword](../src/cp0.lisp#L91)), and at level 1 or 2 rewrites the
first ([src/cpletrec.lisp](../src/cpletrec.lisp)). The translator has
neither ([src/alpha.scm:191](../src/alpha.scm#L191)), so at level 0 both
fail, and `case-lambda` fails at every level. The validator rejects them. To
make either one core, change the translator, the continuation transform,
the validator and this document together.

The translator has more than core: `let`, `cond`, `do`, `let-syntax`,
`define-syntax`, `delay` and the other macros of R4RS, which it was
written for and is itself bootstrapped with. They aren't core, because
the passes before it would take `(let ((x '1)) x)` for a call. Two
definitions of the runtime use them, `$delay` and `$delay-force`, and
skip `host-eval` for that reason
([src/psyntax.lisp:1623](../src/psyntax.lisp#L1623),
[src/r7rs/front.lisp:573](../src/r7rs/front.lisp#L573)).

## Differences from R4RS and R5RS

| | R4RS and R5RS | Core |
|---|---|---|
| Derived expressions (`let`, `cond`, `case`, `do`, `delay`, ...) | in the language | none: expanded |
| Macros (`syntax-rules`) | in the language | none: expanded |
| `if` | alternate optional | alternate required |
| Bodies | definitions, then one or more expressions | one expression |
| Internal `define` | allowed | none: the `letrec*` call |
| Constants | a vector must be quoted | needn't be |
| `letrec` violation | an error, unspecified what happens | detected (R6RS) |
| Order of a call's operands | unspecified | left to right |
| `values`, `call-with-values`, `dynamic-wind`, `eval` | R5RS only | calls of primitives |
| More or fewer values than a continuation takes | unspecified | Lisp's rule in a one-value context: the first, or `()` if none. A front end that must raise an error checks for itself. |
| Shadowing a standard name | allowed | not allowed (rule 4) |
| Redefining a standard procedure | R5RS: affects only the program's own references | not allowed: a front end gives the program's variable another name |
| `(primitive x)` | none | the host's `x` |

Proper tail calls, first-class re-entrant continuations and strictness are
Scheme's, as is that only `#f` is false. With `--continuations=escape` a continuation can't be re-entered
after its `call/cc` returns (docs/configuration.md). The code is the same
core either way.

## The validator

```sh
QUASISCHEME_CHECK_CORE=1 bin/quasischeme prog.scm
QUASISCHEME_CHECK_CORE=1 scripts/check.sh --quick
```

With `QUASISCHEME_CHECK_CORE=1`, `check-core` checks each form at the four
entries named at the top, before any pass reads it. A bad one signals the
Lisp error `qsx::invalid-core`, which names the bad subform and the form
it is in:

```text
invalid core form: a variable bound twice: X
  in: (LAMBDA (X X) X)
```

The names print as Lisp symbols, as in the optimizer's trace. Off, the
cost is one test of a variable per top-level form.

- It enforces the grammar and the eight rules, and nothing else: not
  arities, nor whether a global exists.
- It doesn't recurse, so nesting costs heap, not control stack. It
  doesn't enter quoted data.
- A library already in the compiled-library cache isn't expanded, so its
  forms aren't checked. Set `QUASISCHEME_LIBRARY_CACHE=0` to check
  libraries too, as the test runners do.
- A program's own handler can catch the error.
  `qsx::*core-forms-checked*` and `qsx::*core-forms-rejected*` count forms
  whatever the program does.
- Code that calls the translator itself isn't checked:
  `r7rs:translate`, a Scheme macro called from Lisp
  ([src/interop.lisp:646](../src/interop.lisp#L646)), and the compiling of
  psyntax's image. The tests check the image's forms.

`tests/run-core-language-tests.lisp` has the accepted and rejected
forms.
