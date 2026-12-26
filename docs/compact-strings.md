# Compact strings

A Scheme string is a `(simple-array character (*))`. In SBCL a character is
four bytes there, so a program that joins and cuts long strings spends its time
moving memory: r7rs-benchmarks' `string` took nine times as long as in Hawk,
whose strings are bytes. Since QSM-0.53 a long string of ASCII takes one byte a
character. The code is `src/compact-strings.lisp`.

## What a compact string is

SBCL's base strings take a byte a character, but only ASCII fits in one, and
`string-set!` may store any character in a string, which must stay the same
object. An object can't grow in place. So a compact string is an array header,
the kind that an adjustable array has, over a simple base string:

    header: length, …, data ──▶ simple-base-string
                          └──▶ (simple-array character (*)), once widened

When a character that isn't ASCII is stored in it, `widen-string` makes a wide
copy of the data and puts it in the header. Whoever holds the string holds the
header and sees the change. The kind of the header changes too, so Common Lisp
sees a `(and string (not simple-array))` of characters. The new data goes in
before the header's kind changes, and our code asks the data what it is, so a
thread reading the string meanwhile gets a character of it, old or new.

A header takes 64 bytes and reading a character through it takes two more
loads, so only strings of at least 256 characters are compact
(`QUASISCHEME_COMPACT_STRINGS`: another length, or 0 for none). Shorter ones,
and any with other characters, are as they were.

## Which strings are

What makes a new string looks at the result's length first, and only at a long
one's characters, eight at a time: `string-append`, `substring`, `string-copy`,
`list->string`, `string-map`, `string-upcase` and `-downcase`, `utf8->string`,
`get-output-string`, `read-line`, `read-string`, and their like in R6RS, Chez,
Racket and Guile mode. `make-string`'s is wide: it's there to be filled.
Literals and symbols' names are wide.

## Writing code that takes a string

- `stringp`, not `simple-string-p`. `length`, `string=`, `replace`,
  `write-string`, `sxhash` and the rest of Common Lisp take a compact string.
- A character of a user's string: `(qs::string-char s i)`, which has the two
  usual kinds in line. Storing one: `(setf (qs::string-char s i) c)`, always.
  `(setf (char s i) c)` is an error for a compact string and a character past
  ASCII. `qs::fill-string` and `qs::move-string` in place of `fill` and
  `replace` into a user's string, for the same reason.
- A new string for the user from a Common Lisp function: `(qs::made-string s)`,
  and `(qs::copy-string s start end)` in place of `subseq` and `copy-seq`.
  Theirs can be a base string, in which no other character can be stored.
- A flag in an array's header (immutable strings) is on
  `(qs::string-storage s)`.
- SBCL's foreign calls take a simple string only. An encapsulation gives them
  one; `sb-unix:unix-open` and its like need `(qs::plain-string s)`.
- A library that copies a string that isn't simple, each time it's called
  (CL-PPCRE): give it `(qs::string-storage s)`.

`QUASISCHEME_COMPACT_STRINGS=1` makes every new string of ASCII compact. The
suites, the command-line tests and the Racket and Guile programs pass that way
too, and `difftest.py` has it as the configuration `compact-strings`. It's the
quickest way to find code that forgot.

Elsewhere than in SBCL nothing is compact, and `compact-string-p` is false.

## What was considered

- **Every string its own kind of object**, with the data in a slot: no longer
  a Common Lisp string, so each call between Lisp and Scheme would convert.
- **Base strings alone, when no `string-set!` is in the program**: a program
  can't be known whole here. `eval`, libraries loaded later and Lisp code may
  store a character in any string.
- **A base string turned into something else in place** when it must be
  widened: SBCL keeps base strings on pages its collector doesn't look for
  pointers in, so the pointer to the wide string would be missed.
