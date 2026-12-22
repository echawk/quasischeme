# Compiler pipeline and intermediate representations

QuasiScheme lowers Scheme source to a shared core Scheme language. The
shared back end opens and optimizes core forms, prepares full continuations
where needed, and generates Common Lisp. The host Lisp compiles the result
to ordinary functions that use the host's calling convention. Some
evaluation paths can also interpret the generated Lisp.
On SBCL, full continuations use stack inspection and can resume through
compiler-generated state machines. The Guile bytecode VM has its own
instruction representation and can also compile regions to Lisp.
[Core evaluation](../src/psyntax.lisp#L1103),
[continuations](continuations.md),
[VM code generation](../src/guile/vm-jit.lisp#L205).

## Front ends

| Dialect or entry point | Path to Common Lisp |
|---|---|
| Revised Report (R1RS, `--rrs`), R2RS, R3RS, R4RS and IEEE Scheme | Each mode selects its report's interaction libraries and applies its reader rules. Its definitions and expressions go to psyntax's top-level expander and the shared core back end. [Report setup](../src/reports/reports.lisp#L180), [report evaluation](../src/reports/reports.lisp#L239), [top-level expansion](../src/psyntax.lisp#L1794). |
| R5RS | The public R5RS API and CLI expand through psyntax in an R5RS environment. The CLI's file compiler collects expanded top-level forms and passes them to the shared back end. The classic `qs:scheme-eval` entry point takes Scheme datums straight to the Scheme-to-Lisp translator and the host's `eval`. [R5RS API](../src/api.lisp#L270), [R5RS environment](../src/r7rs/front.lisp#L642), [CLI route](../contrib/cli/cli.lisp#L537), [classic evaluator](../src/eval.lisp#L27). |
| R6RS | The Scheme reader and psyntax handle libraries and program imports. Psyntax expands a program into dependency information and core forms, which its host hook sends to the shared back end. [R6RS system](../quasischeme.asd#L189), [program expansion](../src/psyntax.lisp#L1774), [evaluation hook](../src/psyntax.lisp#L135). |
| R7RS | The front end reads R7RS forms and translates `define-library` declarations and import sets into a form psyntax accepts. File programs then use the R6RS program expander and the shared back end. Interactive forms use the top-level expander with R7RS bindings. [Reader](../src/r7rs/front.lisp#L95), [program evaluation](../src/r7rs/front.lisp#L608), [REPL evaluation](../src/r7rs/front.lisp#L689), [CLI program compilation](../contrib/cli/cli.lisp#L467). |
| Chez | Chez compatibility code reads annotated forms, selects Chez mode in psyntax, and handles Chez-specific top-level forms and imports. Psyntax expansion feeds the shared back end. [Environment setup](../src/chez/chez.lisp#L659), [top-level evaluation](../src/chez/chez.lisp#L673), [file loading](../src/chez/chez.lisp#L698). |
| Guile source | The Guile reader supplies datums to Guile's macro expander. When the Guile expander is unavailable, QuasiScheme's pre-expander supplies Tree-IL. The Tree-IL compiler lowers either result. Lowering turns lexical references and Guile module accesses into core bindings and operations. The result goes to the shared back end. [Reader](../src/guile/reader.lisp#L134), [transformer selection](../src/guile/boot.lisp#L290), [macro expansion](../src/guile/boot.lisp#L392), [Tree-IL lowering](../src/guile/compile.lisp#L427), [native evaluation](../src/guile/boot.lisp#L350). |
| Guile compiled modules | Guile's compiler emits `.go` files. QuasiScheme loads those files into its Guile VM and dispatches their bytecode, including calls across the VM/native boundary. The optional JIT or AOT backend generates Common Lisp directly from instruction regions. [Module loading](../src/guile/boot.lisp#L887), [VM loader](../src/guile/vm.lisp#L1629), [VM application](../src/guile/vm.lisp#L282), [region compiler](../src/guile/vm-jit.lisp#L205), [AOT compiler](../src/guile/vm-jit.lisp#L303). |
| Racket | Racket's own expander, booted from its extracted linklet, processes module source. It calls QuasiScheme's `compile-linklet`. The linklet compiler strips source correlations, analyses bindings and lowers to Scheme core. Instantiation imports and exports variables through Racket instances. The shared back end can compile a whole linklet or separate pieces, with optional FASL caching. [Expander boot](../src/racket/linklet/sources.lisp#L115), [linklet API](../src/racket/linklet/api.lisp#L202), [lowering](../src/racket/linklet/compiler.lisp#L1206), [instantiation](../src/racket/linklet/api.lisp#L434), [whole and split compilation](../src/racket/cache.lisp#L285). |

The report front ends share the psyntax image. During bootstrap,
QuasiScheme translates the syntax-case image to Lisp and compiles it.
During evaluation, the loaded expander calls the Lisp host hook when
it has core ready to run.
[Image compilation](../src/psyntax.lisp#L1529),
[host hook](../src/psyntax.lisp#L135).

## Intermediate representations

| Representation | Producer | Consumer |
|---|---|---|
| Source datums, optionally annotated with source locations | [Scheme reader](../src/read.scm#L47), [Chez annotated reader](../src/chez/chez.lisp#L698), [R7RS reader](../src/r7rs/front.lisp#L95), [Guile reader](../src/guile/reader.lisp#L134) | [Psyntax top-level expander](../src/psyntax.lisp#L1794), [Guile macro expander](../src/guile/boot.lisp#L392) |
| Guile Tree-IL, records for lexical references, applications, bindings and other Guile IR forms | [Guile expansion](../src/guile/boot.lisp#L392), [Tree-IL record definitions](../src/guile/compile.lisp#L37), [fallback pre-expander](../src/guile/compile.lisp#L1564) | [Tree-IL-to-core compiler](../src/guile/compile.lisp#L427) |
| Racket linklet datum, potentially with correlated source annotations, then a parsed linklet with import groups, exports and body | [Racket expander's compile hook](../src/racket/linklet/api.lisp#L202), [decorrelation and parsing](../src/racket/linklet/compiler.lisp#L88) | [Linklet analysis](../src/racket/linklet/compiler.lisp#L176), [core lowering](../src/racket/linklet/compiler.lisp#L864) |
| [Core Scheme](core-language.md) S-expressions, with explicit `quote`, `lambda`, `set!`, `if`, `begin`, bindings and applications | [Psyntax evaluation hook](../src/psyntax.lisp#L135), [Guile lowering](../src/guile/compile.lisp#L427), [compiled Racket linklet](../src/racket/cache.lisp#L30) | [Host evaluation](../src/psyntax.lisp#L932), [file compiler](../src/compiled-files.lisp#L47), [CLI program compiler](../contrib/cli/cli.lisp#L404) |
| Opened and optimized core S-expressions, with resolved primitive references and eligible bindings rewritten | [Primitive opening and top-level normalization](../src/psyntax.lisp#L797), [core optimization](../src/cp0.lisp#L782) | [Continuation transform or direct translation](../src/psyntax.lisp#L1103) |
| Continuation machine description with locals, statements and resume sites, then core augmented with internal forms such as `%machine`, `%site` and `%return` | [Machine builder and lowering](../src/continuations.lisp#L2747), [continuation transform](../src/continuations.lisp#L3008) | [Core translator](../src/psyntax.lisp#L1125), [Lisp machine macro](../src/continuations.lisp#L1129) |
| Translator node tree of tagged vectors, including calls, constants and references to shared lexical-variable nodes | [Alpha conversion](../src/alpha.scm#L26), [node layouts](../src/node.scm#L11) | [Common Lisp generator](../src/generate.scm#L26), [translator driver](../src/translate.scm#L8) |
| Common Lisp forms such as `labels`, `let` and `funcall`, with Lisp macros for machine operations | [Lisp generator](../src/generate.scm#L26), [Lisp post-passes](../src/psyntax.lisp#L1125) | [Host evaluator/compiler](../src/psyntax.lisp#L1043), [CLI thunk compiler](../contrib/cli/cli.lisp#L377), [native file compiler](../src/compiled-files.lisp#L98) |
| Host Lisp functions or FASLs | [Host evaluator/compiler](../src/psyntax.lisp#L1043), [native file compiler](../src/compiled-files.lisp#L98) | [Top-level execution](../src/continuations.lisp#L423), [Racket linklet instantiation](../src/racket/linklet/api.lisp#L434) |
| Guile ELF image, bytecode and code pointers, plus callable VM program objects | [ELF decoder](../src/guile/vm-elf.lisp#L45), [image loader](../src/guile/vm.lisp#L1225), [VM program](../src/guile/vm.lisp#L140) | [VM dispatch](../src/guile/vm.lisp#L572), [VM region selection](../src/guile/vm-jit.lisp#L84) |
| Guile VM instruction regions, then Lisp `tagbody` forms and compiled region functions | [Region walker](../src/guile/vm-jit.lisp#L84), [region Lisp generator](../src/guile/vm-jit.lisp#L177), [region compiler](../src/guile/vm-jit.lisp#L205) | [JIT dispatch entry](../src/guile/vm-jit.lisp#L224), [AOT image compiler](../src/guile/vm-jit.lisp#L303) |

The shared optimizer normalizes recursive bindings, propagates constants
and removes dead bindings. Level 2 recovers types, merges equivalent
recursive procedures and identifies stack-allocation candidates.
Full-continuation mode then transforms procedures that
can capture a continuation. Escape-only mode sends the optimized
forms directly to the translator.
[Optimization passes](../src/cp0.lisp#L782),
[continuation mode branch](../src/psyntax.lisp#L1103).

## Trace an R7RS program

Save this as `pipeline.scm`. The addition around `call/cc` gives the
continuation a place to resume, and the continuation argument gives the
optimizer a constant expression to fold.

```scheme
(import (scheme base) (scheme write))
(write (+ 1 (call/cc (lambda (k) (k (+ 2 4))))))
(newline)
```

From the repository root, rebuild the saved CLI, emit the program's Lisp
with the optimizer trace enabled, and run the program. The environment
keeps build caches and temporary files under the repository.

```sh
S="$PWD/build/check/pipeline-trace"
mkdir -p "$S/cache" "$S/tmp"
export XDG_CACHE_HOME="$S/cache" TMPDIR="$S/tmp"
export QUASISCHEME_LIBRARY_CACHE_DIRECTORY="$S/cache/qslib"
export QUASISCHEME_GUILE_CACHE_DIRECTORY="$S/cache/guile"
export PYTHONDONTWRITEBYTECODE=1
scripts/cap 370 make -C contrib/cli
QUASISCHEME_OPTIMIZE_TRACE=1 scripts/cap 45 bin/quasischeme --r7rs \
    --emit-lisp pipeline.scm > "$S/emitted.lisp"
scripts/cap 45 bin/quasischeme --r7rs pipeline.scm
```

The excerpts below come from a run on SBCL. Generated names vary with
each run. Ellipses mark omitted subforms or fields.

1. **Read and expand.** The reader returns the import, write and newline
   datums. The R7RS file compiler separates the imports, translates them
   for psyntax, and passes the body to the program expander. In the raw
   expansion, psyntax has already made quotes explicit and renamed the
   lambda argument. At this point the addition still has both operands.

   ```lisp
   (WRITE
    (+ (QUOTE 1)
       (CALL/CC
        (LAMBDA (|g$1u8olovw21$555|)
          (|g$1u8olovw21$555| (+ (QUOTE 2) (QUOTE 4)))))))
   ```

2. **Open and optimize.** The trace appears before the Lisp emitted by
   `--emit-lisp`. After top-level normalization, `cp0 in` contains
   `(+ (QUOTE 2) (QUOTE 4))`. The `cp0 out` expression replaces that
   argument with `(QUOTE 6)`.

   ```lisp
   ;; cp0 in:
   ...
            (|g$1u8ollbb7ou$63510| (+ (QUOTE 2) (QUOTE 4)))
   ...
   ;; cp0 out:
   (:OK
    ...
          (|g$1u8ollbb7ou$63510| (QUOTE 6))
    ...)
   ```

3. **Prepare continuations.** Running `cc-transform` on the optimized
   core produces a `LETREC` for the generated machine. Its `%SITE`
   records a resumption point. The continuation result is assigned to
   a local and the `%L1` block adds `1` and passes the sum to `WRITE`.

   ```lisp
   (SET! |g$1u8olovw21$558| (QUASISCHEME-PSYNTAX::%SITE ...))
   'QUASISCHEME-PSYNTAX::%L1
   (SET! |g$1u8olovw21$557| (+ ... |g$1u8olovw21$558|))
   (WRITE |g$1u8olovw21$557|)
   ```

4. **Build translator nodes.** Between `alpha-top` and `generate-top`,
   the machine binding and its use share the same `LOCAL-VARIABLE`
   vector. The Lisp printer's `#1=` and `#1#` show that identity.

   ```lisp
   #(CALL
     #(LETREC
       (#1=#(LOCAL-VARIABLE |%machineg$1u8olovw21$559| QS:FALSE QS:FALSE QS:FALSE ...))
       ...
       #(LAMBDA COMMON-LISP:NIL
         #(CALL #1#
           (#(CONSTANT 0 QS:FALSE) #(CONSTANT QS:FALSE COMMON-LISP:T)
            #(CONSTANT QS:FALSE COMMON-LISP:T))))
       QS:FALSE)
     COMMON-LISP:NIL)
   ```

5. **Generate Lisp.** In the CLI's emitted form the machine becomes a
   local function in `labels`. The site descriptor refers to that
   function. The generated continuation body invokes its argument
   with `'6`.

   ```lisp
   (quasischeme-psyntax::%site
    (vector
     #'scheme::|%machineg$1u8ollbb7ou$63514|
     'nil 1 0)
    (|LIBRARY psyntax host|::%escape-call/cc
     ...))
   ```

6. **Compile and run.** The CLI compiles the generated Lisp as a host
   function. Passing the same translated form to SBCL's `compile`
   yields `T` from `compiled-function-p` and a `disassembly for (LAMBDA
   ()` header. Running the CLI program prints:

   ```text
   7
   ```

To inspect the interactive version, run
`scripts/cap 45 bin/quasischeme --r7rs` and enter the following. The
`,lisp` command uses the current mode's expansion path and prints its
generated Lisp. The repeated expression then runs normally.
[REPL command](../src/repl/commands.lisp#L242).

```text
r7rs> ,lisp (+ 1 (call/cc (lambda (k) (k (+ 2 4)))))
...
(quasischeme-psyntax::%return
 (qs:scheme+ '1 scheme::|g$1u8ollclae6$63510|))
...
r7rs> (+ 1 (call/cc (lambda (k) (k (+ 2 4)))))
7
```

The same REPL's `,asm (+ 1 (call/cc (lambda (k) (k (+ 2 4)))))`
compiles the expression and shows the host disassembly.
[Assembly command](../src/repl/commands.lisp#L254).

To print the internal forms from steps 1, 3 and 4, run the trace probe
from the repository root with the same scratch environment.
[Trace probe](../notes/QSM-0.9/trace.lisp).

```sh
scripts/cap 90 sbcl --dynamic-space-size 4GB --control-stack-size 500MB \
    --script notes/QSM-0.9/trace.lisp pipeline.scm
```
