# QSM-0.55 — Reading, characters and strings in Guile mode; symbols' names

- **Status:** done
- **Branch:** `ticket/QSM-0.55-gaps`
- **Builder:** Claude
- **Date:** 2026-12-27

Two gaps: the programs that took twice Hawk's time or more, and those that took
up to 20 times as long in Guile mode as in R7RS mode. I profiled 30 of them.

**Symbols' names** (`browse`, every mode). `SYMBOL-PLIST` is a full call on SBCL,
and the optimizer's `%cp-symbol-name` another; both are in line now, and a kept
name always has the type that `string-ref` open-codes. The functions of the
runtime are also compiled without SBCL's debug catch block, which saved and
restored the binding stack at each call (`call-without-debug-catch` in the asd).

**Strings that change** (`slatex` in Guile mode). Each `string-set!` looked the
string up in three locked weak tables: is it read-only, does it share its
characters, is it already marked as changed? A string that has been changed and
shares with none has a flag in its header on SBCL (`mark-plain-string`), which is
all that the next change looks at. A substring that shares, or being made
read-only, takes the flag away.

**A variable that keeps changing** (`compiler`). Whether a call site may keep the
frames of what it calls is cached for each variable, until some variable's
procedure changes. `compiler` sets a few procedure variables all the time, so
every site asked again. After 64 changes a variable is "restless": it is never
judged safe, and its changes don't disturb the others' answers.

**Read** (`sum1`, `read1`, `dynamic`). Guile's reader is Scheme, a character at a
time, and makes its forty local procedures anew at each call. `src/guile/read.lisp`
reads a datum from the port's buffer if all of it is plain, and consumes nothing
otherwise, so that Guile's reader does the rest, errors included. What it leaves:
anything not ASCII, `#|`, `#;`, keywords, arrays, bytevectors, characters with
rarer names, options or extensions that are set, data nested over 1000 deep, and
ports other than files, strings and bytevectors when the datum isn't in the buffer
yet. Guile records the line and column of every pair, vector, string and flonum
that is read. An entry in a weak table with a list for each was then most of the
time, so they go into a journal first (two vectors, one weak), and into the table
when source properties are first asked for.

**Characters** (`cat`, `wc`). `read-char` and `write-char` do an ASCII character
in one procedure rather than five, and `eof-object?` is a primitive for the
compiler, as it is for Guile's.

**Flonums and complex numbers in what a file exports** (`fibfp`, `mbrot`,
`mbrotZ`). Every definition of a Guile file escapes, to its module, so the types
of its arguments aren't known. A procedure that escapes gets a flonum version too
now, for the calls of it that are in the file, and a clone is kept if it only
leads to one that takes flonums: the program calls `run`, which has no
arguments, and `run` the loop with flonums. Two faults in the types came with
it: a predicate of what has no type yet counted both branches of its `if`, and a
flonum result that meets a value of another type in an `if` made SBCL return it
boxed. `make-rectangular`, `real-part`, `floor`, `char->integer` and a dozen
others are primitives for the compiler where the root module's variable is the
host's own procedure. R7RS, R6RS and Racket libraries get the versions too.

**Tests** (`puzzle`, `maze`, `parsing`). An `or` or `and` in a test was
wrapped whole in the check for Emacs Lisp's nil, which hid it from the
optimizer; the check is at its leaves now, and only where one could be nil. A
`case` with more than 12 keys goes to the host's `memq`, in line.

**Checked variables** (`conform`). The check that a definition is not used
before it's made was taken for a call that may capture a continuation, so that
the frame was saved around it, in every mode.

On the way: `string-upcase!` and `string-downcase!` return the string, as
Guile's do, and `write` puts no braces around a symbol with `'`, `` ` `` or `,`
after its first character.

Guile's own tests found two faults. Integers between Guile's fixnums and SBCL's had
no source properties. And `statprof` failed when its timer went off while it
counted calls, as `program-address-range` had no answer for a procedure that Lisp
compiled; that was older, and showed or not with the time the test took.
