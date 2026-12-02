#!/usr/bin/env python3
"""Interrupt cold CLI runs and recover damaged entries in the same caches."""

import argparse
import os
from pathlib import Path
import subprocess
import tempfile
import time


ROOT = Path(__file__).resolve().parents[1]
CAP = ROOT / "scripts/cap"


def run(cli, program, env, seconds, *args):
    result = subprocess.run(
        [CAP, str(seconds), cli, "--no-userinit", *args, program],
        env=env, stdin=subprocess.DEVNULL, capture_output=True, text=True,
    )
    if result.returncode != 0 or result.stdout != "42\n":
        raise RuntimeError(f"{program}: status {result.returncode}\n{result.stdout}{result.stderr}")


def interrupt(cli, program, env, seconds, cache, pattern, *args):
    """Have cap kill the process group as soon as a cold write is visible."""
    with subprocess.Popen(
        [CAP, str(seconds), cli, "--no-userinit", *args, program],
        env=env, stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
    ) as process:
        while process.poll() is None:
            if next(cache.glob(pattern), None) is not None:
                process.terminate()
                process.wait()
                stdout, stderr = process.communicate()
                if process.returncode != 143 or stdout:
                    raise RuntimeError(
                        f"cache interruption: status {process.returncode}, {stdout!r}, {stderr!r}"
                    )
                return
            time.sleep(0.01)
        stdout, stderr = process.communicate()
        raise RuntimeError(
            f"cache write never observed: status {process.returncode}, {stdout!r}, {stderr!r}"
        )


def library_test(cli, scratch, env, seconds):
    source = scratch / "lib"
    source.mkdir()
    clauses = " ".join(f"(({i}) {i})" for i in range(250))
    (source / "fixture.sld").write_text(f"""
(define-library (fixture)
  (import (scheme base))
  (export answer)
  (begin (define (answer n) (case n {clauses} (else -1)))))
""")
    program = scratch / "library.scm"
    program.write_text("""
(import (scheme base) (scheme read) (scheme write) (fixture))
(read-char)
(write (answer 42))
(newline)
""")
    cache = Path(env["QUASISCHEME_LIBRARY_CACHE_DIRECTORY"])
    interrupt(cli, program, env, seconds, cache, "*/*.lisp", "-L", source)
    run(cli, program, env, seconds, "-L", source)
    entries = [entry for entry in cache.glob("*/*.fasl") if "-" not in entry.stem]
    if len(entries) != 1:
        raise RuntimeError(f"expected one published library cache file, found {entries}")
    entries[0].write_bytes(b"truncated")
    run(cli, program, env, seconds, "-L", source)
    if entries[0].read_bytes() == b"truncated":
        raise RuntimeError("damaged library was loaded from source but its cache was not replaced")
    print("LIBRARY-CACHE-RECOVERY: PASS", flush=True)


def racket_test(cli, scratch, env, seconds):
    dependency = scratch / "dependency.rkt"
    dependency.write_text("#lang racket/base\n(provide answer)\n(define answer 42)\n")
    program = scratch / "racket.rkt"
    program.write_text('#lang racket/base\n(require "dependency.rkt")\n(displayln answer)\n')
    cache = Path(env["QUASISCHEME_LIBRARY_CACHE_DIRECTORY"]).parent / "racket"
    interrupt(cli, program, env, seconds, cache, "*/*.meta", "--racket")
    run(cli, program, env, seconds, "--racket")
    entries = list(cache.glob("*/zo/**/dependency_rkt.zo"))
    if len(entries) != 1:
        raise RuntimeError(f"expected a published module cache file, found {entries}")
    entries[0].write_bytes(b"#~")
    run(cli, program, env, seconds, "--racket")
    if entries[0].read_bytes() == b"#~":
        raise RuntimeError("damaged module was loaded from source but its cache was not replaced")
    print("RACKET-CACHE-RECOVERY: PASS", flush=True)
    racket_core_test(cli, program, env, seconds, cache)


def racket_core_test(cli, program, env, seconds, cache):
    env = dict(env, QUASISCHEME_RACKET_CORE="1", QUASISCHEME_RACKET_PRELOAD="")
    run(cli, program, env, seconds, "--racket")
    cores = [entry for entry in cache.glob("*/core-*") if not entry.suffix]
    if len(cores) != 1:
        raise RuntimeError(f"expected a published saved image, found {cores}")
    truncated_size = cores[0].stat().st_size // 2
    with cores[0].open("r+b") as core:
        core.truncate(truncated_size)
    run(cli, program, env, seconds, "--racket")
    if cores[0].stat().st_size <= truncated_size:
        raise RuntimeError("damaged saved image was not replaced")
    cores[0].chmod(0o600)
    run(cli, program, env, seconds, "--racket")
    if not os.access(cores[0], os.X_OK):
        raise RuntimeError("non-executable saved image was not replaced")
    print("RACKET-CORE-RECOVERY: PASS", flush=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--cli", type=Path, default=ROOT / "bin/quasischeme")
    parser.add_argument("--limit", type=int, default=900, help="limit in seconds for each process")
    parser.add_argument("--mode", choices=("library", "racket", "both"), default="both")
    parser.add_argument("--scratch", type=Path, default=ROOT / "build/check")
    args = parser.parse_args()
    args.scratch.mkdir(parents=True, exist_ok=True)
    scratch = Path(tempfile.mkdtemp(prefix="cache-recovery-", dir=args.scratch.resolve()))
    (scratch / "tmp").mkdir()
    env = dict(os.environ, XDG_CACHE_HOME=str(scratch / "cache"), TMPDIR=str(scratch / "tmp"),
               QUASISCHEME_LIBRARY_CACHE_DIRECTORY=str(scratch / "cache/libraries"),
               QUASISCHEME_GUILE_CACHE_DIRECTORY=str(scratch / "cache/guile"),
               QUASISCHEME_LIBRARY_CACHE="1", QUASISCHEME_RACKET_CORE="0",
               QUASISCHEME_RACKET_ZO="1", PYTHONDONTWRITEBYTECODE="1")
    print(f"Cache recovery fixtures in {scratch}", flush=True)
    cli = args.cli.resolve()
    if args.mode in ("library", "both"):
        library_test(cli, scratch, env, args.limit)
    if args.mode in ("racket", "both"):
        racket_test(cli, scratch, env, args.limit)


if __name__ == "__main__":
    main()
