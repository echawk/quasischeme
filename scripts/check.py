#!/usr/bin/env python3
"""Run the QuasiScheme suites and compare their tallies with the baseline."""

import argparse
from concurrent.futures import ThreadPoolExecutor
import fcntl
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile

from sbcl_refs import unguarded_references


ROOT = Path(__file__).resolve().parent.parent
QUICK = ("syntax-case", "r7rs", "r5rs", "continuation", "interop")
LISP_COMMANDS = {
    "sbcl": ["sbcl", "--dynamic-space-size", "1GB", "--control-stack-size", "64MB", "--script"],
    "ecl": ["ecl", "--norc", "--load"],
    "ccl": ["ccl", "--no-init", "--batch", "--load"],
}


def baseline(host):
    document = (ROOT / "docs/harness/baseline.md").read_text(encoding="utf-8")
    match = re.search(r"(?m)^```json\n(.*?)^```$", document, re.DOTALL)
    if not match:
        raise ValueError("missing JSON tally table in docs/harness/baseline.md")
    data = json.loads(match[1])
    floors = data.get(host, {})
    if not isinstance(floors, dict) or any(type(n) is not int or n < 0 for n in floors.values()):
        raise ValueError(f"invalid tally floors for {host}")
    ref_limit = data.get("unguarded-sbcl-refs", 0)
    if type(ref_limit) is not int or ref_limit < 0:
        raise ValueError("invalid unguarded-sbcl-refs limit")
    warnings = data.get("compiler-warnings", {})
    for platform, files in warnings.items():
        if not files or any(len(counts) != 2 or any(type(n) is not int or n < 0 for n in counts)
                            for counts in files.values()):
            raise ValueError(f"invalid compiler-warnings counts for {platform}")
    return floors, ref_limit, warnings


def warning_counts(output):
    """Return the platform and {file: (warnings, style-warnings)} that
    scripts/warnings.lisp printed, or None if it did not finish."""
    summary = re.search(r"^Compiler warnings: (\d+) warnings, (\d+) style-warnings \[(\S+)\]$",
                        output, re.MULTILINE)
    if not summary:
        return None
    files = {name: (int(warnings), int(style)) for name, warnings, style in re.findall(
        r"^(.+): (\d+) warnings, (\d+) style-warnings$", output, re.MULTILINE)}
    if totals(files) != (int(summary[1]), int(summary[2])):
        return None
    return summary[3], files


def totals(files):
    return tuple(sum(counts[i] for counts in files.values()) for i in (0, 1))


def baseline_entry(platform, files):
    """The baseline's JSON for a platform, several files to a line."""
    items = [f"{json.dumps(name)}: [{warnings}, {style}]"
             for name, (warnings, style) in sorted(files.items())]
    lines, line = [], ""
    for i, item in enumerate(items):
        item += "," if i < len(items) - 1 else ""
        if line and len(line) + len(item) > 90:
            lines.append(line)
            line = ""
        line += (" " if line else "") + item
    lines.append(line)
    return f"    {json.dumps(platform)}: {{\n" + "".join(f"      {line}\n" for line in lines) + "    }\n"


def tally(name, output):
    """Return passed count, total count, and any failures outside the tally."""
    if name == "host-load":
        if re.search(r"^HOST-RUNTIME: PASS$", output, re.MULTILINE):
            return 1, 1, None
    elif name == "r6rs":
        match = re.search(r"^R6RS: (\d+) tests passed, (\d+) failed\b", output, re.MULTILINE)
        if match:
            passed, failed = map(int, match.groups())
            errors = re.search(r"^.+\s+\d+ passed\s+\d+ failed[ \t]+\S", output, re.MULTILINE)
            return passed, passed + failed, "R6RS program error or timeout" if errors else None
    elif name == "srfi-programs":
        match = re.search(r"^SRFIs: all (\d+) test programs passed\b", output, re.MULTILINE)
        if match:
            count = int(match[1])
            return count, count, None
        match = re.search(r"^SRFIs: (\d+) of (\d+) test programs passed\b", output, re.MULTILINE)
        if match:
            return int(match[1]), int(match[2]), None
    elif name == "difftest":
        match = re.search(r"^(\d+) of (\d+) programs differed\b", output, re.MULTILINE)
        if match:
            differed, total = map(int, match.groups())
            return total - differed, total, None
    else:
        pattern = r"^(\d+) of (\d+) CLI tests passed$" if name == "cli" else (
            r"^[^:\n]+: (\d+) of (\d+) tests passed\b")
        matches = list(re.finditer(pattern, output, re.MULTILINE))
        if matches:
            match = matches[-1]
            errors = None
            if name == "r7rs":
                counters = re.search(r"\((\d+) forms raised errors, (\d+) unreadable\)",
                                     output[match.end():].split("\n", 1)[0])
                if counters and (int(counters[1]) or int(counters[2])):
                    errors = "R7RS reader or evaluator errors"
            return int(match[1]), int(match[2]), errors
    return None, None, "missing suite tally"


def risen_files(files, limits, output):
    """Say which files have more warnings than the baseline, and list theirs."""
    for name, counts in sorted(files.items()):
        old = limits.get(name, (0, 0))
        if counts[0] > old[0] or counts[1] > old[1]:
            yield (f"{name}: {old[0]} to {counts[0]} warnings, "
                   f"{old[1]} to {counts[1]} style-warnings")
            kinds = [kind for kind, i in (("warning", 0), ("style-warning", 1)) if counts[i] > old[i]]
            found = [line for line in output.splitlines()
                     if any(re.match(rf"{kind} {re.escape(name)}[: ]", line) for kind in kinds)]
            yield from (f"  {line}" for line in found[:20])
            if len(found) > 20:
                yield f"  and {len(found) - 20} more in the log"


def suite_command(host, runner):
    command = [*LISP_COMMANDS[host], str(runner)]
    if host != "sbcl":
        command += ["--eval", "(uiop:quit)"]
    return command


def environment(scratch):
    env = dict(os.environ)
    temp = scratch / "tmp"
    temp.mkdir()
    cache = scratch / "cache"
    cache.mkdir()
    env.update(
        XDG_CACHE_HOME=str(cache),
        XDG_STATE_HOME=str(scratch / "state"),
        TMPDIR=str(temp),
        TMP=str(temp),
        TEMP=str(temp),
        QUASISCHEME_LIBRARY_CACHE_DIRECTORY=str(cache / "libraries"),
        QUASISCHEME_GUILE_CACHE_DIRECTORY=str(cache / "guile"),
        ASDF_OUTPUT_TRANSLATIONS="(:output-translations :enable-user-cache :ignore-inherited-configuration)",
        PYTHONDONTWRITEBYTECODE="1",
    )
    return env


def run_logged(scratch, name, command, timeout, env):
    log = scratch / f"{name}.log"
    with log.open("w") as out:
        result = subprocess.run(
            [str(ROOT / "scripts/cap"), str(timeout), *command],
            cwd=ROOT, env=env, stdin=subprocess.DEVNULL, stdout=out, stderr=subprocess.STDOUT,
        )
    return result.returncode, log


def home_paths():
    # Source distributions have no Git index. A linked worktree has a .git file.
    if not (ROOT / ".git").exists():
        return ""
    result = subprocess.run(
        ["git", "grep", "-nIoE", "-e", r"/(Users|home)/[[:alnum:]_.-]+/", "--", ".",
         # Upstream scripts and test fixtures retain their literal paths.
         ":(exclude,literal)bench/r7rs-benchmarks/bench",
         ":(exclude,literal)src/srfi/reference/srfi-275/tests/test-relative.scm",
         ":(exclude,literal)vendor/guile-test-suite/tests/srfi-119.test"],
        cwd=ROOT, capture_output=True, text=True, errors="replace", timeout=30,
    )
    if result.returncode not in (0, 1):
        raise ValueError(f"git grep failed: {result.stderr.strip()}")
    return result.stdout


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    mode = parser.add_mutually_exclusive_group()
    mode.add_argument("--quick", action="store_true", help="run the five core suites (default)")
    mode.add_argument("--full", action="store_true", help="run all applicable suites")
    parser.add_argument("--lisp", choices=LISP_COMMANDS, default="sbcl")
    args = parser.parse_args()
    if not shutil.which(args.lisp):
        parser.error(f"{args.lisp} is not installed")
    try:
        floors, ref_limit, warning_limits = baseline(args.lisp)
        paths = home_paths()
        ref_count = sum(1 for _ in unguarded_references(ROOT))
    except (OSError, ValueError, AttributeError, TypeError, subprocess.TimeoutExpired) as error:
        parser.error(str(error))
    if paths:
        print("Tracked files contain absolute home-directory paths:", file=sys.stderr)
        print(paths, end="", file=sys.stderr)
        return 1
    if ref_count > ref_limit:
        print(f"Unguarded SBCL references rose from {ref_limit} to {ref_count}. "
              "List references with python3 -B scripts/sbcl_refs.py.", file=sys.stderr)
        return 1

    work = ROOT / "build/check"
    destinations = (work, ROOT / "bin") if args.full and args.lisp == "sbcl" else (work,)
    for destination in destinations:
        if not destination.resolve().is_relative_to(ROOT):
            parser.error(f"{destination.relative_to(ROOT)} must resolve inside the checkout")
    work.mkdir(parents=True, exist_ok=True)
    scratch = Path(tempfile.mkdtemp(prefix=f"{args.lisp}-", dir=work))
    env = environment(scratch)
    print(f"Logs in {scratch.relative_to(ROOT)}", flush=True)
    failed = False

    def report(name, status, passed=None, total=None, reason=None):
        nonlocal failed
        result = {"host": args.lisp, "suite": name, "status": status, "passed": passed, "total": total}
        if reason is not None:
            result["reason"] = reason
        if status == "fail":
            failed = True
        print("TALLY " + json.dumps(result, sort_keys=True), flush=True)

    def verify(name, command, timeout, suite_env=env):
        status, log = run_logged(scratch, name, command, timeout, suite_env)
        passed, total, error = tally(name, log.read_text(encoding="utf-8", errors="replace"))
        floor = floors.get(name, 1)
        if status == 124:
            error = f"timed out after {timeout} seconds"
        elif status != 0:
            error = f"exit {status}"
        elif error is None and passed != total:
            error = f"{total - passed} failures"
        elif error is None and passed < floor:
            error = f"{passed} passed below baseline {floor}"
        if error:
            error += f" ({log.relative_to(ROOT)})"
        return name, "fail" if error else "pass", passed, total, error

    lisp_env = dict(env, QUASISCHEME_LIBRARY_CACHE="0")
    def ratchet_warnings():
        nonlocal failed
        result = {"ratchet": "compiler-warnings", "host": args.lisp}
        if args.lisp != "sbcl":
            result.update(status="skip", reason="counts are of SBCL's diagnostics")
            print("RATCHET " + json.dumps(result, sort_keys=True), flush=True)
            return
        # It compiles the whole project into the cache that the suites then load.
        status, log = run_logged(scratch, "warnings", suite_command("sbcl", ROOT / "scripts/warnings.lisp"),
                                 480, lisp_env)
        output = log.read_text(encoding="utf-8", errors="replace")
        counted = warning_counts(output) if status == 0 else None
        details = []
        if counted is None:
            result.update(status="fail", reason=f"no count, exit {status} ({log.relative_to(ROOT)})")
        else:
            platform, files = counted
            now = totals(files)
            result.update(platform=platform, warnings=now[0], **{"style-warnings": now[1]})
            entry = scratch / "compiler-warnings.json"
            entry.write_text(baseline_entry(platform, files), encoding="utf-8")
            if platform not in warning_limits:
                result.update(status="unrecorded",
                              reason=f"no baseline for this platform; {entry.relative_to(ROOT)} has its entry")
            else:
                limits = warning_limits[platform]
                limit = totals(limits)
                result["limit"] = limit
                if now[0] > limit[0] or now[1] > limit[1]:
                    result.update(status="fail", reason=f"count rose ({log.relative_to(ROOT)})")
                    details = risen_files(files, limits, output)
                else:
                    result["status"] = "pass"
                    if now != limit:
                        result["reason"] = f"count fell: lower the baseline to {entry.relative_to(ROOT)}"
        if result["status"] == "fail":
            failed = True
        print("RATCHET " + json.dumps(result, sort_keys=True), flush=True)
        for line in details:
            print(line, file=sys.stderr)

    ratchet_warnings()

    suites = list(QUICK)
    if args.full:
        suites.extend(
            name for runner in sorted((ROOT / "tests").glob("run-*-tests.lisp"))
            if (name := runner.name.removeprefix("run-").removesuffix("-tests.lisp")) not in QUICK
        )
    def verify_lisp(name):
        if name in ("sbcl", "fast-layer", "guile-vops") and args.lisp != "sbcl":
            return name, "skip", None, None, "suite requires SBCL"
        runner = ROOT / f"tests/run-{name}-tests.lisp"
        if args.lisp == "ecl":
            # QSM-0.7a: the first ECL suite builds the native expander.
            # library's compiles two of Chez mode's procedures through C.
            timeout = 600 if name == QUICK[0] else 480 if name == "library" else 240
        else:
            timeout = 180 if args.full else (120 if name == QUICK[0] else 90)
        return verify(name, suite_command(args.lisp, runner), timeout, lisp_env)

    if args.full or args.lisp == "ecl":
        # An interrupted cold ECL build can leave dependencies to compile.
        # Keep later suites from racing to write the same native outputs.
        for name in suites:
            report(*verify_lisp(name))
    else:
        # Compile the API once before the remaining suites share its ASDF cache.
        report(*verify_lisp(suites[0]))
        with ThreadPoolExecutor(max_workers=len(suites) - 1) as workers:
            for result in workers.map(verify_lisp, suites[1:]):
                report(*result)

    if args.full:
        cli_suites = ("cli", "srfi-programs", "difftest")
        if args.lisp != "sbcl":
            for name in cli_suites:
                report(name, "skip", reason="suite requires the saved SBCL CLI")
        else:
            # Full runs share bin/quasischeme even though their logs and caches are private.
            try:
                lock_fd = os.open(work / "cli.lock", os.O_RDWR | os.O_CREAT | os.O_NOFOLLOW, 0o600)
            except OSError as error:
                for name in cli_suites:
                    report(name, "fail", reason=f"could not open build/check/cli.lock: {error.strerror}")
                return 1
            with os.fdopen(lock_fd, "r+") as lock:
                fcntl.flock(lock, fcntl.LOCK_EX)
                status, log = run_logged(scratch, "cli-build", ["make", "-C", "contrib/cli"], 600, env)
                if status:
                    for name in cli_suites:
                        report(name, "fail", reason=f"CLI build exit {status} ({log.relative_to(ROOT)})")
                else:
                    binary = str(ROOT / "bin/quasischeme")
                    report(*verify("cli", ["sh", "contrib/cli/test.sh", binary], 900))
                    report(*verify("srfi-programs", ["sh", "tests/run-srfi-tests.sh", binary], 3600))
                    difftest = ["python3", "-B", "tests/fuzz/difftest.py", "--count", "8",
                                "--seed", "42", "--keep", str(scratch / "fuzz"),
                                "--configs", "default,O0,O2,no-fast,interpret,guile-mode,gc-stress",
                                "--oracles", "chez,chibi,racket"]
                    report(*verify("difftest", difftest, 900))
    return int(failed)


if __name__ == "__main__":
    raise SystemExit(main())
