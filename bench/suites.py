#!/usr/bin/env python3
"""Time Scheme benchmark suites besides r7rs-benchmarks, on Quasischeme's
R7RS mode and Chez Scheme:

  chicken    mario-goulart/chicken-benchmarks, progs/general: 69 programs
  bglstone   manuel-serrano/bglstone (Bigloo's), its Gambit versions: 15

They're fetched at a fixed commit and not copied here.  Each is made one
R7RS program, the same for every system: the names it uses imported, a
prelude of the few it takes from its own system (property lists, fixnum
operations by Bigloo's names), and the expression the suite times timed:
once to warm up, then until --seconds have passed, the fastest run kept.
Compiling isn't timed.  Chez Scheme runs with bench/chez-native, its own
procedures under R7RS's names.

  python3 bench/suites.py setup
  python3 bench/suites.py run [--system NAME] [--results FILE] [suite/program ...]
  python3 bench/suites.py table [--results FILE]
"""
import argparse, json, math, os, re, subprocess, sys

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(HERE)
BUILD = os.path.join(ROOT, "build", "suites")
NATIVE = os.path.join(HERE, "chez-native")
HAWK_NATIVE = os.path.join(HERE, "hawk-native")
SUITES = {
    "chicken": ("https://github.com/mario-goulart/chicken-benchmarks",
                "1d9734c6dff9923650183b5a1f750b7dcd8a9fcc"),
    "bglstone": ("https://github.com/manuel-serrano/bglstone",
                 "759c3e37d382cbbfc693d6b226aa0efb47661478"),
}
# Nothing to time (0), another expander's output (psyntax), files written or
# read past R7RS's means (fprint, kernwyk-tail, slatex), or forms of their
# own system's (records, CUT, a macro written with DEFINE-MACRO)
SKIP = {"chicken/0", "chicken/psyntax", "chicken/slatex", "chicken/fprint", "chicken/kernwyk-tail",
        "chicken/knucleotide", "chicken/nbody", "chicken/ray2", "bglstone/maze",
        "bglstone/nucleic"}
LIBRARIES = ["base", "char", "complex", "cxr", "file", "inexact", "lazy", "read", "time", "write"]

HARNESS = """
(define (bench-time name thunk)
  (define (seconds j) (/ (inexact j) (jiffies-per-second)))
  (thunk)
  (let ((limit (* BENCH-SECONDS (jiffies-per-second))))
    (let loop ((n 0) (total 0) (best #f))
      (if (and (< total limit) (< n 1000))
          (let* ((start (current-jiffy)) (value (thunk)) (time (- (current-jiffy) start)))
            (loop (+ n 1) (+ total time) (if (or (not best) (< time best)) time best)))
          (begin (newline) (display "+TIME+ ") (write (seconds best)) (display " ") (write n) (newline)))))
  (thunk))
"""

PRELUDE = {  # name -> (names it needs, definition)
    "put!": (["$plists"], "(define (put! s k v) (let* ((l (hashtable-ref $plists s '())) (e (assq k l))) (if e (set-cdr! e v) (hashtable-set! $plists s (cons (cons k v) l)))))"),
    "get": (["$plists"], "(define (get s k . d) (let ((e (assq k (hashtable-ref $plists s '())))) (if e (cdr e) (and (pair? d) (car d)))))"),
    "$plists": ([], "(define $plists (make-eq-hashtable))"),
    "print": ([], "(define (print . l) (for-each display l) (newline))"),
    "display*": ([], "(define (display* . l) (for-each display l))"),
    "pretty-print": ([], "(define (pretty-print x . port) (apply write x port) (apply newline port))"),
    "add1": ([], "(define (add1 x) (+ x 1))"),
    "sub1": ([], "(define (sub1 x) (- x 1))"),
    "arithmetic-shift": ([], "(define (arithmetic-shift n s) (bitwise-arithmetic-shift n s))"),
    "void": ([], "(define (void . l) (if #f #f))"),
    "current-milliseconds": ([], "(define (current-milliseconds) (quotient (* 1000 (current-jiffy)) (jiffies-per-second)))"),
    "exact->inexact": ([], "(define (exact->inexact x) (inexact x))"),
    "inexact->exact": ([], "(define (inexact->exact x) (exact x))"),
    "define-constant": ([], "(define-syntax define-constant (syntax-rules () ((_ x e) (define x e))))"),
    "make-hash-table": ([], "(define (make-hash-table . l) (make-hashtable equal-hash equal?))"),
    "hash-table-set!": ([], "(define (hash-table-set! t k v) (hashtable-set! t k v))"),
    "hash-table-ref/default": ([], "(define (hash-table-ref/default t k d) (hashtable-ref t k d))"),
    "hash-table-update!/default": ([], "(define (hash-table-update!/default t k f d) (hashtable-update! t k f d))"),
    "hash-table->alist": ([], "(define (hash-table->alist t) (let-values (((k v) (hashtable-entries t))) (map cons (vector->list k) (vector->list v))))"),
    "gensym": (["$count"], "(define (gensym . l) (set! $count (+ $count 1)) (string->symbol (string-append \"g\" (number->string $count))))"),
    "$count": ([], "(define $count 0)"),
    "fatal-error": ([], "(define (fatal-error m . l) (error m l))"),
    "assert": ([], "(define-syntax assert (syntax-rules () ((_ e) (if e #t (error \"assertion failed\" 'e)))))"),
    "foldr": ([], "(define (foldr f z l) (if (null? l) z (f (car l) (foldr f z (cdr l)))))"),
    "foldl": ([], "(define (foldl f z l) (if (null? l) z (foldl f (f z (car l)) (cdr l))))"),
    "repeat": ([], "(define-syntax repeat (syntax-rules () ((_ n . b) (do ((i n (- i 1))) ((= i 0)) . b))))"),
    "exit": ([], "(define (exit . l) #f)"),
    "runtime": ([], "(define (runtime) 0)"),
    "bind-exit": ([], "(define-syntax bind-exit (syntax-rules () ((_ (k) . b) (call-with-current-continuation (lambda (k) . b)))))"),
    "string-index": ([], "(define (string-index s c) (let loop ((i 0)) (cond ((= i (string-length s)) #f) ((char=? c (string-ref s i)) i) (else (loop (+ i 1))))))"),
}
for bgl, r6 in {"<fx": "fx<?", "<=fx": "fx<=?", "-fx": "fx-", "+fx": "fx+", "*fx": "fx*", ">fx": "fx>?",
                ">=fx": "fx>=?", "=fx": "fx=?", "<fl": "fl<?", "<=fl": "fl<=?", "-fl": "fl-", "+fl": "fl+",
                "*fl": "fl*", "/fl": "fl/", ">fl": "fl>?", "=fl": "fl=?", "bit-or": "fxior", "bit-and": "fxand",
                "bit-xor": "fxxor"}.items():
    PRELUDE[bgl] = ([], f"(define-syntax {bgl} (syntax-rules () ((_ x y) ({r6} x y))))")
for bgl, r6 in {"negfl": "fl-", "cosfl": "flcos", "sinfl": "flsin", "atanfl": "flatan", "sqrtfl": "flsqrt",
                "bit-not": "fxnot", "zerofx?": "fxzero?"}.items():
    PRELUDE[bgl] = ([], f"(define-syntax {bgl} (syntax-rules () ((_ x) ({r6} x))))")
for bgl in ("/fx", "quotientfx"):
    PRELUDE[bgl] = ([], f"(define-syntax {bgl} (syntax-rules () ((_ x y) (quotient x y))))")
for bgl in ("remainderfx",):
    PRELUDE[bgl] = ([], f"(define-syntax {bgl} (syntax-rules () ((_ x y) (remainder x y))))")

R6RS = {
    "(rnrs arithmetic fixnums)": "fx+ fx- fx* fx=? fx<? fx>? fx<=? fx>=? fxzero? fxand fxior fxxor fxnot fxmax fxmin",
    "(rnrs arithmetic flonums)": "fl+ fl- fl* fl/ fl=? fl<? fl>? fl<=? fl>=? flcos flsin flatan flsqrt",
    "(rnrs arithmetic bitwise)": "bitwise-and bitwise-ior bitwise-xor bitwise-not bitwise-arithmetic-shift",
    "(rnrs hashtables)": "make-eq-hashtable make-hashtable equal-hash hashtable-ref hashtable-set! hashtable-update! hashtable-entries",
}

TOKEN = re.compile(r'"(?:\\.|[^"\\])*"|#\\(?:[a-zA-Z]+|.)|;[^\n]*|\#\|.*?\|\#|[()\[\]]|[^\s()\[\]";]+', re.S)


def form_end(text, start):
    """Where the parenthesized form that starts at START ends."""
    depth = 0
    for m in TOKEN.finditer(text, start):
        if m.group() in "([":
            depth += 1
        elif m.group() in ")]":
            depth -= 1
            if depth == 0:
                return m.end()
    raise ValueError("unbalanced")


def r7rs_token(m):
    t = m.group()
    return {"[": "(", "]": ")"}.get(t) or (f"|{t}|" if re.fullmatch(r"\d+[a-z]", t) else t)


def names_in(text):
    return {t.lstrip("'`,@") for t in TOKEN.findall(text) if t[0] not in '";()[]' and t[:2] != "#\\"}


def drop_forms(text, head):
    while True:
        m = re.search(r"^\(" + re.escape(head) + r"(?=[\s(])", text, re.M)
        if not m:
            return text
        text = text[:m.start()] + text[form_end(text, m.start()):]


def exports():
    table = {}
    for lib in LIBRARIES:
        s = open(os.path.join(NATIVE, "scheme", lib + ".sls")).read()
        s = re.sub(r"^;.*$", "", s, flags=re.M)
        i = s.index("(export")
        for n in s[i + 7:form_end(s, i) - 1].split():
            table.setdefault(n, f"(scheme {lib})")
    for lib, names in R6RS.items():
        for n in names.split():
            table.setdefault(n, lib)
    return table


def program(name, text, seconds):
    """TEXT, a suite's program, as an R7RS program."""
    text = text.replace("#\\Newline", "#\\newline").replace("#\\Space", "#\\space")
    text = drop_forms(text, "cond-expand")
    text = drop_forms(text, "define-macro")
    defined = set(re.findall(r"^\s*\(define(?:-syntax)?\s+\(*([^\s()]+)", text, re.M))
    used = names_in(text)
    timed = ""
    if name.startswith("chicken/"):
        timed = "(define-syntax time (syntax-rules () ((_ e) (bench-time #f (lambda () e)))))\n"
    else:
        # (main '("a.gambit")), last: its output is of every run
        i = max(text.rfind("(main '("), text.rfind("\n(do-bench ") + 1)
        text = text[:i] + "(bench-time #f (lambda () " + text[i:form_end(text, i)] + "))\n"
    prelude, seen = [], set()

    def need(n):
        if n in seen or n in defined or n not in PRELUDE:
            return
        seen.add(n)
        for d in PRELUDE[n][0]:
            need(d)
        prelude.append(PRELUDE[n][1])
    for n in sorted(used):
        need(n)
    head = HARNESS.replace("BENCH-SECONDS", str(seconds)) + timed + "\n".join(prelude) + "\n"
    table = exports()
    imports = {}
    marks = {"quote", "quasiquote", "unquote", "unquote-splicing"}
    for n in (names_in(head) | names_in(text) | marks) & set(table):
        if n in defined and n not in names_in(head):
            continue
        imports.setdefault(table[n], []).append(n)
    lines = ["(import " + "\n        ".join(f"(only {lib} {' '.join(sorted(ns))})" for lib, ns in sorted(imports.items())) + ")"]
    # a name the program defines and the harness uses: the program's is renamed
    for n in sorted(defined & names_in(head) & set(table)):
        text = re.sub(r"(?<![^\s()\[\]'`,@])" + re.escape(n) + r"(?![^\s()\[\]])", "$" + n, text)
    return "\n".join(lines) + "\n" + head + text


def sources():
    out = {}
    d = os.path.join(BUILD, "chicken-src", "progs", "general")
    for f in sorted(os.listdir(d)):
        if f.endswith(".scm"):
            out["chicken/" + f[:-4]] = (os.path.join(d, f), d)
    d = os.path.join(BUILD, "bglstone-src", "src")
    for b in sorted(os.listdir(d)):
        f = os.path.join(d, b, "gambit", b + ".scm")
        if os.path.exists(f):
            out["bglstone/" + b] = (f, os.path.dirname(f))
    return {n: v for n, v in out.items() if n not in SKIP}


def setup(args):
    os.makedirs(BUILD, exist_ok=True)
    for suite, (url, commit) in SUITES.items():
        d = os.path.join(BUILD, suite + "-src")
        if not os.path.exists(d):
            subprocess.run(["git", "clone", "-q", url, d], check=True)
        subprocess.run(["git", "-C", d, "checkout", "-q", commit], check=True)
    print(len(sources()), "programs")


def systems(args):
    chez = args.chez or os.environ.get("CHEZ", "chez")
    return {
        "quasischeme": lambda f: [args.quasischeme, f],
        "chez": lambda f: [chez, "--optimize-level", "2", "--libdirs", NATIVE, "--program", f],
        "hawk": lambda f: [os.environ.get("HAWK", "hawk"), "-I", HAWK_NATIVE,
                           "-A", os.environ.get("HAWK_LIBS", "/usr/local/share/hawk"), f],
    }


def run(args):
    results = json.load(open(args.results)) if os.path.exists(args.results) else {}
    table = systems(args)
    for name, (path, cwd) in sources().items():
        if args.names and name not in args.names and name.split("/")[0] not in args.names:
            continue
        text = open(path, encoding="latin-1").read()
        prog = os.path.join(BUILD, name.replace("/", "-") + ".scm")
        scheme = program(name, text, args.seconds)
        for system in [args.system] if args.system else list(table):
            # Chez reads only R6RS's symbols in a file without this; the
            # others only R7RS's, and Hawk no brackets
            with open(prog, "w") as f:
                f.write("#!chezscheme\n" + scheme if system == "chez"
                        else TOKEN.sub(r7rs_token, scheme))
            best = None
            for _ in range(args.runs):
                try:
                    p = subprocess.run(table[system](prog), cwd=cwd, capture_output=True, text=True,
                                       errors="replace", timeout=args.timeout, stdin=subprocess.DEVNULL)
                    m = re.search(r"\+TIME\+ (\S+) (\d+)", p.stdout)
                    err = (p.stderr or p.stdout[-300:]).strip().split("\n")
                except subprocess.TimeoutExpired:
                    m, err = None, ["timeout"]
                if not m:
                    best = None
                    print(f"{name} {system} FAILED: {' '.join(err)[:250]}", flush=True)
                    break
                t = float(m.group(1))
                best = t if best is None else min(best, t)
            results.setdefault(name, {})[system] = best
            if best is not None:
                print(f"{name} {system} {best * 1000:.3f} ms", flush=True)
            json.dump(results, open(args.results, "w"), indent=1, sort_keys=True)


def show(args):
    results = json.load(open(args.results))
    rows = [(v["quasischeme"] / v["chez"], n, v) for n, v in results.items() if v.get("quasischeme") and v.get("chez")]
    print("| program | Chez Scheme (ms) | Quasischeme (ms) | ratio |\n|---|---:|---:|---:|")
    for r, n, v in sorted(rows, reverse=True):
        print(f"| {n} | {v['chez'] * 1000:.3f} | {v['quasischeme'] * 1000:.3f} | {r:.2f}x |")
    for suite in SUITES:
        rs = sorted(r for r, n, _ in rows if n.startswith(suite + "/"))
        if rs:
            print(f"\n{suite}: {len(rs)} programs, geometric mean {math.exp(sum(map(math.log, rs)) / len(rs)):.2f}x, "
                  f"median {rs[len(rs) // 2]:.2f}x, {sum(r <= 1 for r in rs)} at most 1x, {sum(r > 2 for r in rs)} over 2x")


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("command", choices=["setup", "run", "table"])
    ap.add_argument("names", nargs="*")
    ap.add_argument("--system", choices=["quasischeme", "chez", "hawk"])
    ap.add_argument("--results", default=os.path.join(HERE, "suites-results.json"))
    ap.add_argument("--quasischeme", default=os.path.join(ROOT, "bin", "quasischeme"))
    ap.add_argument("--chez")
    ap.add_argument("--seconds", type=float, default=0.5)
    ap.add_argument("--runs", type=int, default=3)
    ap.add_argument("--timeout", type=float, default=300)
    args = ap.parse_args()
    {"setup": setup, "run": run, "table": show}[args.command](args)


if __name__ == "__main__":
    main()
