#!/usr/bin/env python3
"""Differential testing of Quasischeme's compiler options.

    python3 tests/fuzz/difftest.py [--count N] [--seed S] [--configs a,b,...]
                                   [--keep DIR] [--timeout SECS]
                                   [--oracles chez,chibi,racket,guile] [--guile]

Generates random, terminating R7RS programs (typed, so that they never
signal an error) and runs each under several configurations of
bin/quasischeme -- optimizer levels, continuation modes, the optional
passes and code layers, Guile mode -- and optionally under upstream
Scheme implementations. Every configuration must print the same thing. A
program whose outputs differ is shrunk (whole top-level forms, then the printed
expressions, removed while the difference stays) and kept in --keep
(default tests/fuzz/failures/), with each configuration's output.
With --keep outside the checkout, temporary programs and child caches
also stay outside it.

The programs lean on what has broken before: groups of closures that
refer to each other, made in loops while the collector runs (arm64's
CLOSURE-INIT without a card mark), escapes and re-entries through
call/cc, set! of captured variables, letrec, named let, vectors,
strings and exact arithmetic past the fixnums.
"""

import argparse
import os
from pathlib import Path
import random
import shutil
import subprocess
import sys
import tempfile

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
QS = os.path.join(ROOT, "bin", "quasischeme")
R7RS_HEADER = "(import (scheme base) (scheme write))"

# Each oracle runs the same generated forms under its own program header.
ORACLES = {
    "chez": (("chez", "chezscheme"), ("--script",), "(import (chezscheme))"),
    "chibi": (("chibi-scheme",), (), R7RS_HEADER),
    "racket": (("racket",), (), "#lang racket/base"),
    "guile": (("guile",), ("--r7rs", "--no-auto-compile"), R7RS_HEADER),
}

# name -> (extra arguments, extra environment)
CONFIGS = {
    "default": ([], {}),
    "escape": (["--continuations=escape"], {}),
    "O0": ([], {"QUASISCHEME_OPTIMIZE": "0"}),
    "O1": ([], {"QUASISCHEME_OPTIMIZE": "1"}),
    "O2": ([], {"QUASISCHEME_OPTIMIZE": "2"}),
    "no-fast": ([], {"QUASISCHEME_FAST": "0"}),
    "counted-tail-calls": ([], {"QUASISCHEME_TAIL_CALLS": "3"}),
    "no-flonum-versions": ([], {"QUASISCHEME_FLONUM_VERSIONS": "0"}),
    "no-flonum-expressions": ([], {"QUASISCHEME_FLONUM_EXPRESSIONS": "0"}),
    "no-fixnum-versions": ([], {"QUASISCHEME_FIXNUM_VERSIONS": "0"}),
    "no-integer-ranges": ([], {"QUASISCHEME_INTEGER_RANGES": "0"}),
    "no-modcons": ([], {"QUASISCHEME_MODCONS": "0"}),
    "no-unpack": ([], {"QUASISCHEME_UNPACK": "0"}),
    "no-specialize": ([], {"QUASISCHEME_SPECIALIZE": "0"}),
    "no-cpdx": ([], {"QUASISCHEME_CPDX": "0"}),
    "no-cpletrec": ([], {"QUASISCHEME_CPLETREC": "0"}),
    "no-stack-sites": ([], {"QUASISCHEME_STACK_SITES": "0"}),
    "no-lazy-resumption": ([], {"QUASISCHEME_LAZY_RESUMPTION": "0"}),
    "no-lazy-procedures": ([], {"QUASISCHEME_LAZY_PROCEDURES": "0"}),
    "site-closures": ([], {"QUASISCHEME_SITE_CLOSURES": "1"}),
    "parametric": ([], {"QUASISCHEME_PARAMETRIC": "1"}),
    "interpret": ([], {"QUASISCHEME_EVALUATOR": "interpret"}),
    # every new string of ASCII compact, however short (src/compact-strings.lisp)
    "compact-strings": ([], {"QUASISCHEME_COMPACT_STRINGS": "1"}),
    "guile-mode": (["--guile"], {"QUASISCHEME_GUILE_CACHE": "0"}),
    # each top-level form apart, not a file's definitions together (src/guile/units.lisp)
    "guile-forms": (["--guile"], {"QUASISCHEME_GUILE_CACHE": "0", "QUASISCHEME_GUILE_UNITS": "0"}),
    # collections every 256 KB: what goes wrong across one (a store
    # without its card mark) shows
    "gc-stress": ([], {"QUASISCHEME_NURSERY": "256"}),
    # the program as a Chez script; and run again, by the machine code kept
    # from the first time (src/code-cache.lisp)
    "chez-mode": (["--chez", "--script"], {"QUASISCHEME_LIBRARY_CACHE": "0"}),
    "chez-kept": (["--chez", "--script"], {}),
    "kept": ([], {}),
    "guile-gc-stress": (["--guile"], {"QUASISCHEME_GUILE_CACHE": "0", "QUASISCHEME_NURSERY": "256"}),
}


class Gen:
    """Random expressions of a type, over the variables in scope."""

    def __init__(self, rng):
        self.rng = rng
        self.n = 0

    def fresh(self, prefix="v"):
        self.n += 1
        return "%s%d" % (prefix, self.n)

    def pick(self, *xs):
        return self.rng.choice(xs)

    def chance(self, p):
        return self.rng.random() < p

    def vars_of(self, env, ty):
        return [v for v, t in env.items() if t == ty]

    # --- integers ---------------------------------------------------------
    def int_(self, env, d):
        vs = self.vars_of(env, "int")
        if d <= 0 or self.chance(0.25):
            if vs and self.chance(0.7):
                return self.rng.choice(vs)
            return str(self.rng.choice([0, 1, 2, 3, 7, -5, 100, 4611686018427387903,
                                         -4611686018427387904, 12345678901234567890]))
        k = self.rng.randrange(18)
        a = lambda: self.int_(env, d - 1)
        if k == 0: return "(+ %s %s)" % (a(), a())
        if k == 1: return "(- %s %s)" % (a(), a())
        if k == 2: return "(* %s %s)" % (a(), a())
        if k == 3: return "(%s %s (+ 1 (abs %s)))" % (self.pick("quotient", "remainder", "modulo"), a(), a())
        if k == 4: return "(if %s %s %s)" % (self.bool_(env, d - 1), a(), a())
        if k == 5: return "(length %s)" % self.list_(env, d - 1)
        if k == 6: return "(vector-length %s)" % self.vec(env, d - 1)
        if k == 7: return "(string-length %s)" % self.str_(env, d - 1)
        if k == 8:
            v = self.fresh()
            return "(let ((%s %s)) %s)" % (v, a(), self.int_(dict(env, **{v: "int"}), d - 1))
        if k == 9: return self.loop(env, d)
        if k == 10: return "(%s %s %s)" % (self.pick("max", "min"), a(), a())
        if k == 11: return self.callcc(env, d)
        if k == 12: return self.apply_fn(env, d)
        if k == 13: return "(fold-ints %s)" % self.list_(env, d - 1)
        if k == 14:
            vs2 = self.vars_of(env, "int")
            if vs2:
                v = self.rng.choice(vs2)
                state, change = self.fresh("state"), self.fresh("change")
                # Keep mutation within this operand. Schemes may evaluate
                # operands in different orders.
                return "(let ((%s %s)) (let ((%s (lambda () (set! %s (+ %s %s))))) (%s) %s))" % (
                    state, v, change, state, state, a(), change, state)
            return a()
        if k == 15: return "(vector-ref %s 0)" % self.nonempty_vec(env, d - 1)
        if k == 16: return self.flonum_sweeps()
        return self.closure_group(env, d)

    def nonempty_vec(self, env, d):
        return "(make-vector (+ 1 (modulo %s 5)) %s)" % (self.int_(env, d - 1), self.int_(env, d - 1))

    def loop(self, env, d):
        i, acc = self.fresh("i"), self.fresh("acc")
        n = self.rng.choice([3, 10, 200, 3000])
        lp = self.fresh("lp")
        body_env = dict(env, **{i: "int", acc: "int"})
        step = "(+ %s (remainder %s 1000003))" % (acc, self.int_(body_env, d - 2))
        return "(let %s ((%s 0) (%s %s)) (if (= %s %d) %s (%s (+ %s 1) %s)))" % (
            lp, i, acc, self.int_(env, d - 1), i, n, acc, lp, i, step)

    def flonum_sweeps(self):
        """A nest of loops over vectors of flonums, perhaps one twice, which
        may get a version that works on unboxed copies (src/cpunpack.lisp).
        Its value says which elements are below their neighbors."""
        v, w, i, j, n, a, up = (self.fresh(x) for x in ("v", "w", "i", "j", "n", "a", "up"))
        size = self.rng.choice([1, 9, 70, 150])
        index = lambda: self.pick(i, "(- %s %s 1)" % (n, i), "(modulo (+ %s %s) %s)" % (i, j, n),
                                  "(modulo (* %s 7) %s)" % (i, n))
        def flonum(d):
            if d == 0:
                return self.pick("(vector-ref %s %s)" % (v, index()), "(vector-ref %s %s)" % (w, index()), a, "1.5",
                                 # not J itself: 0 times a flonum is 0 in Chez, 0.0 elsewhere
                                 "(+ 1 %s)" % j)
            return "(%s %s %s)" % (self.pick("+", "-", "+", "*"), flonum(d - 1), flonum(d - 1))
        store = lambda: "(vector-set! %s %s (* 0.25 %s))" % (self.pick(v, w), index(), flonum(self.rng.randrange(1, 4)))
        stores = " ".join(store() for _ in range(self.rng.randrange(1, 4)))
        if self.chance(0.3):
            stores = "(if (< (vector-ref %s %s) 1.0) (begin %s) %s)" % (v, i, stores, store())
        ramp = lambda x, s: "(let %s ((%s (make-vector %d %s)) (%s 0)) (if (= %s %d) %s (begin (vector-set! %s %s (+ %s (* 0.125 %s))) (%s %s (+ %s 1)))))" % (
            up, x, size, s, i, i, size, x, x, i, s, i, up, x, i)
        return ("(let* ((%s %s) (%s %s) (%s %d) (%s (vector-ref (vector %s) 0)))"
                " (do ((%s 0 (+ %s 1))) ((= %s %d)) (do ((%s 0 (+ %s 1))) ((= %s %s)) %s))"
                " (do ((%s 1 (+ %s 1)) (%s 0 (+ (* 2 (modulo %s 1000003)) (if (< (vector-ref %s %s) (vector-ref %s (- %s 1))) 1 0)))) ((>= %s %s) %s)))") % (
            v, ramp(v, self.pick("0.5", "-1.5")), w, v if self.chance(0.3) else ramp(w, "2.5"), n, size, a,
            self.pick("0.75", "0.75", "2", "1/4"),
            j, j, j, self.rng.choice([1, 3, 12]), i, i, i, n, stores,
            i, i, up, up, w, i, v, i, i, n, up)

    def callcc(self, env, d):
        k = self.fresh("k")
        inner = dict(env)
        body = self.int_(inner, d - 1)
        if self.chance(0.5):
            # escape from inside a computation
            return "(call/cc (lambda (%s) (+ %s (%s %s))))" % (k, self.int_(env, d - 1), k, body)
        return "(call/cc (lambda (%s) %s))" % (k, body)

    def apply_fn(self, env, d):
        x = self.fresh("x")
        body = self.int_(dict(env, **{x: "int"}), d - 1)
        if self.chance(0.5):
            return "((lambda (%s) %s) %s)" % (x, body, self.int_(env, d - 1))
        return "(apply (lambda (%s . rest) (+ %s (length rest))) (list %s %s))" % (
            x, body, self.int_(env, d - 1), self.int_(env, d - 1))

    def closure_group(self, env, d):
        """Mutually referring closures over several variables, made in a
        loop that allocates, then walked: a GC between the closures'
        allocations once lost the younger ones."""
        names = [self.fresh("f") for _ in range(self.rng.choice([2, 4, 6]))]
        caps = [self.fresh("c") for _ in range(self.rng.choice([1, 3, 6]))]
        defs = []
        for j, f in enumerate(names):
            nxt = names[(j + 1) % len(names)]
            defs.append("(%s (lambda (n) (if (<= n 0) (+ %s) (%s (- n 1)))))" % (
                f, " ".join(caps), nxt))
        i = self.fresh("i")
        return ("(let loop ((%s 0) (keep '())) (if (= %s 50) (apply + (map (lambda (g) (g 7)) keep)) "
                "(let (%s) (letrec (%s) (loop (+ %s 1) (cons %s (if (> (length keep) 20) (cdr keep) keep)))))))") % (
            i, i, " ".join("(%s %s)" % (c, self.int_(env, d - 2)) for c in caps),
            " ".join(defs), i, names[0])

    # --- other types ------------------------------------------------------
    def bool_(self, env, d):
        a = lambda: self.int_(env, d - 1)
        k = self.rng.randrange(7)
        if d <= 0 or k == 0: return self.pick("#t", "#f")
        if k == 1: return "(%s %s %s)" % (self.pick("<", "=", ">", "<=", ">="), a(), a())
        if k == 2: return "(not %s)" % self.bool_(env, d - 1)
        if k == 3: return "(and %s %s)" % (self.bool_(env, d - 1), self.bool_(env, d - 1))
        if k == 4: return "(or %s %s)" % (self.bool_(env, d - 1), self.bool_(env, d - 1))
        if k == 5: return "(even? %s)" % a()
        return "(equal? %s %s)" % (self.list_(env, d - 1), self.list_(env, d - 1))

    def list_(self, env, d):
        k = self.rng.randrange(6)
        if d <= 0 or k == 0:
            return "(list %s)" % " ".join(self.int_(env, 0) for _ in range(self.rng.randrange(4)))
        if k == 1: return "(cons %s %s)" % (self.int_(env, d - 1), self.list_(env, d - 1))
        if k == 2: return "(map (lambda (x) (+ x %s)) %s)" % (self.int_(env, d - 1), self.list_(env, d - 1))
        if k == 3: return "(reverse %s)" % self.list_(env, d - 1)
        if k == 4: return "(vector->list %s)" % self.vec(env, d - 1)
        return "(iota-list (modulo %s 50))" % self.int_(env, d - 1)

    def vec(self, env, d):
        k = self.rng.randrange(4)
        if d <= 0 or k == 0: return "(vector %s)" % " ".join(self.int_(env, 0) for _ in range(self.rng.randrange(4)))
        if k == 1: return "(list->vector %s)" % self.list_(env, d - 1)
        if k == 2:
            v = self.fresh("vec")
            return "(let ((%s %s)) (vector-set! %s 0 %s) %s)" % (v, self.nonempty_vec(env, d - 1), v, self.int_(env, d - 1), v)
        return self.nonempty_vec(env, d)

    def str_(self, env, d):
        k = self.rng.randrange(4)
        if d <= 0 or k == 0: return '"%s"' % self.pick("", "a", "hello", "λx")
        if k == 1: return "(string-append %s %s)" % (self.str_(env, d - 1), self.str_(env, d - 1))
        if k == 2: return "(number->string %s)" % self.int_(env, d - 1)
        return "(list->string (map (lambda (c) c) (string->list %s)))" % self.str_(env, d - 1)

    def any_(self, env, d):
        return self.rng.choice([self.int_, self.bool_, self.list_, self.vec, self.str_])(env, d)

    # --- a program ----------------------------------------------------------
    def program(self, nforms=12, depth=5, reentry=True):
        forms = []
        env = {}
        for _ in range(3):
            g = self.fresh("g")
            forms.append("(define %s %s)" % (g, self.int_(env, 2)))
            env[g] = "int"
        for _ in range(nforms):
            forms.append("(write %s) (newline)" % self.any_(env, depth))
        # a re-entered continuation: full continuations' business (not
        # escape-only ones', which refuse it)
        if reentry:
            forms.append("(let ((k #f) (n 0)) (let ((v (call/cc (lambda (c) (set! k c) 1)))) (set! n (+ n v))) "
                         "(when (< n 5) (k 1)) (write n) (newline))")
        return forms


PRELUDE = """(define (iota-list n) (let loop ((i (- n 1)) (acc '())) (if (< i 0) acc (loop (- i 1) (cons i acc)))))
(define (fold-ints l) (let loop ((l l) (acc 0)) (if (null? l) acc (loop (cdr l) (+ acc (car l))))))
"""


def program_text(header, forms):
    return header + "\n" + PRELUDE + "\n".join(forms) + "\n"


def run(cmd, timeout, env):
    try:
        p = subprocess.run(cmd, stdin=subprocess.DEVNULL, capture_output=True, encoding="utf-8",
                           timeout=timeout, env=env)
        out = p.stdout
        if p.returncode != 0:
            out += "\n[exit %d] %s" % (p.returncode, p.stderr.strip().splitlines()[-1:] if p.stderr else "")
        return out
    except subprocess.TimeoutExpired:
        return "[timeout]"


def outputs(forms, configs, timeout, tmpdir, env):
    paths, results = {}, {}
    for name, (command, extra, header) in configs.items():
        if header not in paths:
            suffix = ".rkt" if header.startswith("#lang") else ".scm"
            path = Path(tmpdir) / ("p-" + name + suffix)
            path.write_text(program_text(header, forms), encoding="utf-8")
            paths[header] = path
        if name in ("kept", "chez-kept"):
            run([*command, paths[header]], timeout, dict(env, **extra))
        results[name] = run([*command, paths[header]], timeout, dict(env, **extra))
    return results


def comparison_failed(outs):
    # Since these programs are terminating and well typed, unanimous
    # errors or timeouts must fail the harness as well.
    results = set(outs.values())
    return len(results) > 1 or any(out == "[timeout]" or "\n[exit " in out for out in results)


def shrink(forms, configs, timeout, tmpdir, env):
    """Remove forms one at a time while the outputs still differ."""
    changed = True
    while changed:
        changed = False
        for i in range(len(forms)):
            trial = forms[:i] + forms[i + 1:]
            if trial and comparison_failed(outputs(trial, configs, timeout, tmpdir, env)):
                forms = trial
                changed = True
                break
    return forms


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--count", type=int, default=20)
    ap.add_argument("--seed", type=int, default=None)
    ap.add_argument("--configs", default="default,O0,no-fast,interpret,guile-mode,gc-stress")
    ap.add_argument("--oracles", default="", help="comma-separated upstream Schemes: chez,chibi,racket,guile")
    ap.add_argument("--guile", action="store_true", help="also GNU Guile, as an oracle")
    ap.add_argument("--keep", default=os.path.join(ROOT, "tests", "fuzz", "failures"))
    ap.add_argument("--timeout", type=int, default=120)
    ap.add_argument("--forms", type=int, default=12)
    ap.add_argument("--depth", type=int, default=5)
    a = ap.parse_args()
    configs = {}
    oracle_names = a.oracles.split(",") if a.oracles else []
    if a.guile:
        oracle_names.append("guile")
    for name in a.configs.split(","):
        if name in ORACLES:
            oracle_names.append(name)
        elif name in CONFIGS:
            args, extra = CONFIGS[name]
            header = ORACLES["chez"][2] if "--chez" in args else R7RS_HEADER
            configs[name] = ([QS, *args], extra, header)
        else:
            ap.error(f"unknown configuration {name!r}")
    if configs and not os.access(QS, os.X_OK):
        ap.error(f"QuasiScheme is missing or not executable: {QS}")
    for name in dict.fromkeys(oracle_names):
        if name not in ORACLES:
            ap.error(f"unknown oracle {name!r}")
        names, args, header = ORACLES[name]
        executable = next(filter(None, map(shutil.which, names)), None)
        if executable is None:
            print(f"Oracle {name} skipped: {' or '.join(names)} unavailable.", flush=True)
            continue
        configs[name] = ([executable, *args], {}, header)
        print(f"Oracle {name}: {executable}", flush=True)
    if not configs:
        ap.error("no runnable configurations")
    seed = a.seed if a.seed is not None else random.randrange(1 << 30)
    failures = 0
    keep = Path(a.keep).resolve()
    external = not keep.is_relative_to(Path(ROOT).resolve())
    # Use the nearest existing directory so a passing run leaves no artifacts.
    scratch = next(path for path in (keep, *keep.parents) if path.is_dir()) if external else None
    env = dict(os.environ)
    with tempfile.TemporaryDirectory(dir=scratch) as tmpdir:
        if external:
            env.update(
                TMPDIR=tmpdir, TMP=tmpdir, TEMP=tmpdir,
                XDG_CACHE_HOME=os.path.join(tmpdir, "cache"),
                XDG_STATE_HOME=os.path.join(tmpdir, "state"),
                QUASISCHEME_LIBRARY_CACHE_DIRECTORY=os.path.join(tmpdir, "libraries"),
                QUASISCHEME_GUILE_CACHE_DIRECTORY=os.path.join(tmpdir, "guile"),
            )
        for n in range(a.count):
            s = seed + n
            forms = Gen(random.Random(s)).program(a.forms, a.depth, reentry="escape" not in configs)
            outs = outputs(forms, configs, a.timeout, tmpdir, env)
            if not comparison_failed(outs):
                print("seed %d: ok (%d configurations agree)" % (s, len(configs)), flush=True)
                continue
            failures += 1
            small = shrink(forms, configs, a.timeout, tmpdir, env)
            outs = outputs(small, configs, a.timeout, tmpdir, env)
            os.makedirs(a.keep, exist_ok=True)
            base = os.path.join(a.keep, "seed-%d" % s)
            with open(base + ".scm", "w", encoding="utf-8") as f:
                f.write(program_text(R7RS_HEADER, small))
            with open(base + ".out", "w", encoding="utf-8") as f:
                for c, o in outs.items():
                    f.write(";;; %s\n%s\n" % (c, o))
            print("seed %d: DIFFERENT -> %s.scm" % (s, base), flush=True)
            groups = {}
            for c, o in outs.items():
                groups.setdefault(o, []).append(c)
            for o, cs in groups.items():
                print("   %s: %s" % (",".join(cs), o.strip()[:200].replace("\n", " | ")), flush=True)
    print("%d of %d programs differed (seeds %d..%d)" % (failures, a.count, seed, seed + a.count - 1))
    sys.exit(1 if failures else 0)


if __name__ == "__main__":
    main()
