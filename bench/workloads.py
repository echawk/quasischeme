#!/usr/bin/env python3
"""Time Racket mode against Racket CS on webracket's closure benchmarks.

    python3 bench/workloads.py setup                  fetch and write the programs
    python3 bench/workloads.py run [NAME ...]         time them on both
    python3 bench/workloads.py table [--before FILE]  Markdown table

These are the 110 programs of the published QuasiScheme comparison
(https://github.com/soegaard/webracket, benchmarks/closures), written by
bench/workloads/emit.rkt into build/workloads/.  Each times 36 batches of
its work in one process and checks nothing itself; the answers are
compared here with the ones Racket's reference gave.  The time of a run
is the median of its last twelve batches, so neither start-up, nor
compiling, nor warming up is in it, and the time kept is the median of
the runs.

"run" adds to the results file, bench/workloads/results.json, which
holds one machine's times in milliseconds: runs of a system replace its
earlier times for the same programs.  It's committed, so that "table
--before" can show what a change did (git show REV:bench/workloads/results.json).
Racket's times are taken again only with --system racket: the same ones serve
until the machine or Racket changes.

  --system racket|quasischeme   only that one (default: both)
  --runs N                      processes per program and system (default 3)
  --jobs N                      programs at a time (default 1: use more to explore, not to record)
  --results FILE                another results file
  --racket FILE, --quasischeme FILE   the commands (default: racket on PATH, bin/quasischeme)
"""

import argparse
from concurrent.futures import ThreadPoolExecutor
import json
import math
import os
from pathlib import Path
import platform
import re
from statistics import median
import subprocess
import sys

ROOT = Path(__file__).resolve().parent.parent
PROGRAMS = ROOT / "build" / "workloads"
RESULTS = ROOT / "bench" / "workloads" / "results.json"
WEBRACKET = "https://github.com/soegaard/webracket"
REVISION = "1e08b1b"  # 2026-12-21; the comparison's kernels
BATCHES = 36


def setup(options):
    source = options.webracket
    if source is None:
        source = ROOT / "build" / "external" / "webracket"
        if not source.exists():
            subprocess.run(["git", "clone", "--quiet", "--filter=blob:none", "--no-checkout", WEBRACKET, source], check=True)
        subprocess.run(["git", "-C", source, "checkout", "--quiet", REVISION, "--", "benchmarks/closures"], check=True)
    subprocess.run([options.racket, ROOT / "bench" / "workloads" / "emit.rkt", source, PROGRAMS], check=True)


def expected():
    """name -> the output it should print."""
    answers = {}
    for line in (PROGRAMS / "expected.rktd").read_text().splitlines():
        name, text = re.fullmatch(r'\("([^"]+)" (".*")\)', line).groups()
        answers[name] = json.loads(text)  # the two agree on \" and \\ escapes
    return answers


def time_once(command, answer, timeout):
    """The sustained milliseconds of one run, or a word for what went wrong."""
    try:
        run = subprocess.run(command, capture_output=True, text=True, errors="replace",
                             timeout=timeout, stdin=subprocess.DEVNULL)
    except subprocess.TimeoutExpired:
        return "timeout"
    samples = [float(line[7:]) for line in run.stderr.splitlines() if line.startswith("SAMPLE ")]
    if run.returncode or len(samples) != BATCHES:
        return "crashed"
    if run.stdout.strip() != answer:
        return "wrong answer"
    return median(samples[24:])


def versions(options, systems):
    found = {}
    if "racket" in systems:
        found["racket"] = subprocess.check_output([options.racket, "--version"], text=True).strip()
    if "quasischeme" in systems:
        text = subprocess.check_output([options.quasischeme, "-V"], text=True)
        found["quasischeme"] = " ".join(
            m.group(1) for m in (re.search(r'\(%s "([^"]+)"' % k, text)
                                 for k in ("version", "git-commit", r"build\.platform")) if m)
    return found


def machine():
    try:
        cpu = re.search(r"model name\s*: (.*)", Path("/proc/cpuinfo").read_text())[1]
    except (OSError, TypeError):
        cpu = platform.processor()
    return f"{cpu}, {platform.system()} {platform.machine()}"


def load(path):
    return json.loads(path.read_text()) if path.exists() else {"times": {}}


def run(options):
    answers = expected()
    names = options.names or sorted(answers)
    unknown = [n for n in names if n not in answers]
    if unknown:
        sys.exit("No such program: " + " ".join(unknown))
    systems = [options.system] if options.system else ["racket", "quasischeme"]
    commands = {"racket": [options.racket], "quasischeme": [options.quasischeme, "--racket"]}
    data = load(options.results)
    data["machine"] = machine()
    data.setdefault("versions", {}).update(versions(options, systems))

    def one(name):
        row = {}
        for system in systems:
            command = commands[system] + [str(PROGRAMS / (name + ".rkt"))]
            times = []
            for _ in range(options.runs):
                t = time_once(command, answers[name], options.timeout)
                times.append(t)
                if isinstance(t, str):
                    break
            row[system] = next((t for t in times if isinstance(t, str)), None) or round(median(times), 5)
        return name, row

    with ThreadPoolExecutor(options.jobs) as pool:
        for name, row in pool.map(one, names):
            data["times"].setdefault(name, {}).update(row)
            print(name, *(f"{s} {t}" for s, t in row.items()), ratio_text(ratio(data["times"][name])), flush=True)
            temporary = options.results.with_suffix(".tmp")
            temporary.write_text(json.dumps(data, indent=1, sort_keys=True) + "\n")
            os.replace(temporary, options.results)
    print(summary(data))


def ratio(row):
    q, r = row.get("quasischeme"), row.get("racket")
    return q / r if isinstance(q, float) and isinstance(r, float) and r > 0 and q > 0 else None


def ratio_text(x):
    return "-" if x is None else f"{x:.2f}x"


def summary(data):
    ratios = sorted(x for x in map(ratio, data["times"].values()) if x is not None)
    if not ratios:
        return "No program has both times."
    return (f"{len(ratios)} programs: geometric mean {math.exp(sum(map(math.log, ratios)) / len(ratios)):.2f}x, "
            f"median {median(ratios):.2f}x, {sum(x <= 1 for x in ratios)} at most 1x, "
            f"{sum(x > 2 for x in ratios)} over 2x")


def table(options):
    data = load(options.results)
    before = load(options.before) if options.before else None
    shown = lambda t: f"{t:.3f}" if isinstance(t, float) else str(t or "-")
    print(f"{data.get('machine')}; {'; '.join(data.get('versions', {}).values())}\n")
    print("| program | Racket CS, ms | Quasischeme, ms | ratio |" + (" before |" if before else ""))
    print("|---|---:|---:|---:|" + ("---:|" if before else ""))
    order = sorted(data["times"].items(), key=lambda item: -(ratio(item[1]) or math.inf))
    for name, row in order:
        old = f" {ratio_text(ratio(before['times'].get(name, {})))} |" if before else ""
        print(f"| {name} | {shown(row.get('racket'))} | {shown(row.get('quasischeme'))} | {ratio_text(ratio(row))} |{old}")
    print("\n" + summary(data))
    if before:
        print("Before: " + summary(before))


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("action", choices=("setup", "run", "table"))
    parser.add_argument("names", nargs="*")
    parser.add_argument("--system", choices=("racket", "quasischeme"))
    parser.add_argument("--runs", type=int, default=3)
    parser.add_argument("--jobs", type=int, default=1)
    parser.add_argument("--timeout", type=int, default=240)
    parser.add_argument("--results", type=Path, default=RESULTS)
    parser.add_argument("--before", type=Path)
    parser.add_argument("--racket", default="racket")
    parser.add_argument("--quasischeme", default=str(ROOT / "bin" / "quasischeme"))
    parser.add_argument("--webracket", type=Path, help="an existing checkout, for setup")
    options = parser.parse_args()
    {"setup": setup, "run": run, "table": table}[options.action](options)


if __name__ == "__main__":
    main()
