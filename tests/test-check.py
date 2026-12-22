"""Exercise the process cap and the check runner with small fixture suites."""

import json
import os
import runpy
from pathlib import Path
import shutil
import signal
import subprocess
import sys
import tempfile
import time
import unittest


ROOT = Path(__file__).resolve().parents[1]
CAP = ROOT / "scripts/cap"
SCRATCH_ROOT = ROOT / "build/check"
SCRATCH_ROOT.mkdir(parents=True, exist_ok=True)


class CapTests(unittest.TestCase):
    def test_status_in_each_shell(self):
        for shell in ("sh", "bash", "zsh"):
            if not shutil.which(shell):
                continue
            with self.subTest(shell=shell):
                result = subprocess.run(
                    [shell, "-c", 'exec "$@"', shell, CAP, "2", "sh", "-c", "exit 23"],
                    timeout=5,
                )
                self.assertEqual(result.returncode, 23)

    def test_kills_child_processes(self):
        with tempfile.TemporaryDirectory(dir=SCRATCH_ROOT) as scratch:
            heartbeat = Path(scratch) / "heartbeat"
            writer = ("import sys,time\nwith open(sys.argv[1],'wb',buffering=0) as heartbeat:"
                      "\n for i in range(60): heartbeat.write(b'.'); time.sleep(.05)")
            result = subprocess.run(
                [CAP, "1", "sh", "-c", '"$@" & wait', "cap-test",
                 sys.executable, "-c", writer, heartbeat],
                capture_output=True, text=True, timeout=5,
            )
            self.assertEqual(result.returncode, 124)
            self.assertIn("timed out after 1 seconds", result.stderr)
            before = heartbeat.stat().st_size
            time.sleep(0.2)
            self.assertGreater(before, 0)
            self.assertEqual(heartbeat.stat().st_size, before)

    def test_signal_interrupting_child_wait(self):
        helper = '''
import runpy, signal, sys, threading
from unittest.mock import patch

class Child:
    pid = 1
    lock = threading.Lock()

    def wait(self, timeout=None):
        with self.lock:
            if timeout is not None:
                signal.raise_signal(signal.SIGTERM)

with patch("subprocess.Popen", return_value=Child()), patch("os.killpg"):
    runpy.run_path(sys.argv[1])["main"](["3", "unused"])
'''
        result = subprocess.run([sys.executable, "-B", "-c", helper, CAP],
                                capture_output=True, text=True, timeout=3)
        self.assertEqual(result.returncode, 128 + signal.SIGTERM, result.stderr)

    def test_invalid_limit(self):
        result = subprocess.run([CAP, "NaN", "true"], capture_output=True, timeout=3)
        self.assertEqual(result.returncode, 2)


class DifferentialTests(unittest.TestCase):
    def test_matching_errors_and_timeouts_fail(self):
        compare = runpy.run_path(str(ROOT / "tests/fuzz/difftest.py"))["comparison_failed"]
        self.assertFalse(compare({"default": "42\n", "O0": "42\n"}))
        for error in ("[timeout]", "prefix\n[exit 70] error"):
            self.assertTrue(compare({"default": error, "O0": error}))

    def test_reference_program_headers_and_missing_oracle(self):
        with tempfile.TemporaryDirectory(dir=SCRATCH_ROOT) as scratch:
            parent = Path(scratch)
            script = parent / "tests/fuzz/difftest.py"
            script.parent.mkdir(parents=True)
            shutil.copy2(ROOT / "tests/fuzz/difftest.py", script)
            binary = parent / "bin"
            binary.mkdir()
            programs = {
                "quasischeme": ("$1", "(import (scheme base) (scheme write))"),
                "chezscheme": ("$2", "(import (chezscheme))"),
                "racket": ("$1", "#lang racket/base"),
            }
            for name, (argument, header) in programs.items():
                launcher = binary / name
                launcher.write_text('#!/bin/sh\n'
                                    f'IFS= read -r header < "{argument}"\n'
                                    f'[ "$header" = \'{header}\' ] || exit 96\n'
                                    'echo 42\n')
                launcher.chmod(0o755)
            keep = parent / "failures"
            command = [sys.executable, script, "--configs", "O0,O2",
                       "--oracles", "chez,racket,chibi", "--count", "1", "--seed", "42",
                       "--forms", "1", "--keep", keep]
            options = dict(cwd=parent, env=dict(os.environ, PATH=str(binary)),
                           capture_output=True, text=True, timeout=10)
            result = subprocess.run(command, **options)
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
            self.assertIn("Oracle chibi skipped", result.stdout)
            self.assertIn("seed 42: ok (4 configurations agree)", result.stdout)
            (binary / "racket").write_text("#!/bin/sh\necho 9\n")
            result = subprocess.run(command, **options)
            self.assertEqual(result.returncode, 1, result.stdout + result.stderr)
            output = (keep / "seed-42.out").read_text()
            self.assertIn(";;; O0\n42\n", output)
            self.assertIn(";;; O2\n42\n", output)
            self.assertIn(";;; racket\n9\n", output)

    def test_external_keep_isolates_programs_and_caches(self):
        with tempfile.TemporaryDirectory(dir=SCRATCH_ROOT) as scratch:
            parent = Path(scratch)
            checkout = parent / "checkout"
            script = checkout / "tests/fuzz/difftest.py"
            script.parent.mkdir(parents=True)
            shutil.copy2(ROOT / "tests/fuzz/difftest.py", script)
            binary = checkout / "bin/quasischeme"
            binary.parent.mkdir()
            binary.write_text(
                '#!/bin/sh\n'
                'for path in "$1" "$TMPDIR" "$XDG_CACHE_HOME" "$XDG_STATE_HOME" '
                '"$QUASISCHEME_LIBRARY_CACHE_DIRECTORY" "$QUASISCHEME_GUILE_CACHE_DIRECTORY"; do\n'
                '  case "$path" in "$PWD"/*) echo "wrote inside checkout" >&2; exit 97;; esac\n'
                'done\n'
                'test -f "$1" || exit 98\n'
                'echo "${QUASISCHEME_OPTIMIZE:-2}"\n'
            )
            binary.chmod(0o755)
            env = dict(os.environ, TMPDIR=str(checkout), XDG_CACHE_HOME=str(checkout),
                       XDG_STATE_HOME=str(checkout), QUASISCHEME_OPTIMIZE="2",
                       QUASISCHEME_LIBRARY_CACHE_DIRECTORY=str(checkout),
                       QUASISCHEME_GUILE_CACHE_DIRECTORY=str(checkout))
            keep = parent / "results" / "failing"
            command = [sys.executable, script, "--keep", keep, "--count", "1", "--seed", "42"]
            result = subprocess.run([*command, "--configs", "default"], cwd=checkout,
                                    env=env, capture_output=True, text=True, timeout=10)
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
            self.assertFalse(keep.exists())
            result = subprocess.run([*command, "--configs", "default,O0"], cwd=checkout,
                                    env=env, capture_output=True, text=True, timeout=10)
            self.assertEqual(result.returncode, 1, result.stdout + result.stderr)
            self.assertTrue((keep / "seed-42.scm").is_file())
            self.assertEqual((keep / "seed-42.out").read_text(), ";;; default\n2\n\n;;; O0\n0\n\n")
            self.assertEqual(set(checkout.iterdir()), {checkout / "bin", checkout / "tests"})
            self.assertEqual(set(parent.iterdir()), {checkout, keep.parent})


class SBCLReferenceTests(unittest.TestCase):
    def test_guard_scope_and_reader_syntax(self):
        scan = runpy.run_path(str(ROOT / "scripts/sbcl_refs.py"))["references_in"]
        source = r'''#+sbcl (list #'sb-ext:guarded)
#+(or (and arm64 sbcl) (and (not ecl) sbcl)) #2A((sb-ext:guarded))
#-sbcl |SB-EXT|:nonportable
#+(or sbcl ecl) sb-ext:also-readable
#-(not sbcl) '(sb-ext:guarded)
#+|SBCL| #.sb-ext:guarded
#-sbcl #+sbcl (sb-ext:guarded)
#| sb-ext:comment #| sb-ext:nested |# |#
"sb-ext:string"
; sb-ext:line-comment
(list #\) #\; sb-ext:bare)
#+(and) #'sb-ext:function-reference'''
        self.assertEqual(scan(source), [
            (3, "|SB-EXT|:nonportable"),
            (4, "sb-ext:also-readable"),
            (11, "sb-ext:bare"),
            (12, "sb-ext:function-reference"),
        ])


class CheckTests(unittest.TestCase):
    def setUp(self):
        scratch = tempfile.TemporaryDirectory(dir=SCRATCH_ROOT)
        self.addCleanup(scratch.cleanup)
        self.root = Path(scratch.name)
        for folder in ("scripts", "tests", "docs/harness", "bin"):
            (self.root / folder).mkdir(parents=True)
        for filename in ("cap", "check.sh", "check.py", "sbcl_refs.py", "warnings.lisp"):
            shutil.copy2(ROOT / "scripts" / filename, self.root / "scripts")
        (self.root / "docs/harness/baseline.md").write_text(
            '# Baseline\n\n' + '```json\n{"sbcl": {"syntax-case": 17}}\n```\n'
        )
        for name in ("syntax-case", "r7rs", "r5rs", "continuation", "interop", "optimizer"):
            self.runner(name).write_text(f"{name}: 17 of 17 tests passed.\n")
        host = self.root / "bin/sbcl"
        host.write_text(
            '#!/bin/sh\n'
            'for dir in "$TMPDIR" "$XDG_CACHE_HOME" "$XDG_STATE_HOME" '
            '"$QUASISCHEME_LIBRARY_CACHE_DIRECTORY" "$QUASISCHEME_GUILE_CACHE_DIRECTORY"; do\n'
            '  case $dir in "$PWD"/build/check/*) ;; *) exit 97 ;; esac\n'
            'done\n'
            'for arg; do case $arg in\n'
            '  *-tests.lisp) cat "$arg"; exit ;;\n'
            '  */scripts/warnings.lisp) cat warnings.out; exit ;;\n'
            'esac; done\n'
            'exit 98\n'
        )
        host.chmod(0o755)
        self.warnings({"src/a.lisp": (1, 2)})
        for name in ("ecl", "ccl"):
            (self.root / "bin" / name).symlink_to("sbcl")
        self.env = dict(os.environ, PATH=f"{host.parent}:{os.environ['PATH']}")

    def runner(self, name):
        return self.root / f"tests/run-{name}-tests.lisp"

    def warnings(self, files, platform="sbcl-9.9.9-test-os"):
        """What scripts/warnings.lisp prints for FILES, {name: (warnings, style-warnings)}."""
        lines = [f"{kind} {name}:{n + 1} in DEFUN F: message {n}"
                 for name, counts in files.items()
                 for kind, count in zip(("warning", "style-warning"), counts) for n in range(count)]
        lines += [f"{name}: {w} warnings, {s} style-warnings" for name, (w, s) in files.items()]
        w, s = (sum(counts[i] for counts in files.values()) for i in (0, 1))
        lines.append(f"Compiler warnings: {w} warnings, {s} style-warnings [{platform}]")
        (self.root / "warnings.out").write_text("\n".join(lines) + "\n")

    def record_warnings(self, entry):
        (self.root / "docs/harness/baseline.md").write_text(
            '```json\n{"compiler-warnings": {' + entry + '}, "sbcl": {}}\n```\n')

    def ratchet(self, result):
        lines = [line for line in result.stdout.splitlines() if line.startswith("RATCHET ")]
        self.assertEqual(len(lines), 1, result.stdout + result.stderr)
        return json.loads(lines[0].removeprefix("RATCHET "))

    def check(self, *args):
        result = subprocess.run([self.root / "scripts/check.sh", *args],
                                cwd=self.root, env=self.env, capture_output=True,
                                text=True, timeout=12)
        tallies = [json.loads(line.removeprefix("TALLY ")) for line in result.stdout.splitlines()
                   if line.startswith("TALLY ")]
        return result, tallies

    def test_quick_hosts_and_cache_isolation(self):
        for host in ("sbcl", "ecl", "ccl"):
            with self.subTest(host=host):
                result, tallies = self.check("--quick", "--lisp", host)
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertEqual(len(tallies), 5)
                self.assertTrue(all(t["status"] == "pass" and t["host"] == host for t in tallies))

    def test_short_success_fails_baseline(self):
        self.runner("syntax-case").write_text("syntax-case: 16 of 16 tests passed.\n")
        result, tallies = self.check("--quick")
        self.assertEqual(result.returncode, 1)
        self.assertIn("below baseline 17", tallies[0]["reason"])

    def test_unguarded_sbcl_reference_fails_ratchet(self):
        src = self.root / "src"
        src.mkdir()
        (src / "sbcl-compiler.lisp").write_text("sb-ext:host-only\n")
        source = src / "ordinary.lisp"
        source.write_text("#+sbcl (sb-ext:guarded)\n")
        result, tallies = self.check("--quick")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(len(tallies), 5)
        source.write_text("#+(or sbcl ecl) (sb-ext:unguarded)\n")
        result, tallies = self.check("--quick")
        self.assertEqual(result.returncode, 1)
        self.assertIn("Unguarded SBCL references rose from 0 to 1", result.stderr)
        self.assertEqual(tallies, [])

    def test_warning_count_of_an_unrecorded_platform_passes(self):
        result, tallies = self.check("--quick")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(len(tallies), 5)
        ratchet = self.ratchet(result)
        self.assertEqual(ratchet["status"], "unrecorded")
        self.assertEqual((ratchet["warnings"], ratchet["style-warnings"]), (1, 2))
        # The entry it writes is what the baseline takes.
        entry, = (self.root / "build/check").glob("*/compiler-warnings.json")
        self.record_warnings(entry.read_text())
        result, _ = self.check("--quick")
        self.assertEqual(self.ratchet(result)["status"], "pass", result.stderr)
        self.assertEqual(result.returncode, 0, result.stderr)

    def test_warning_count_rise_fails_ratchet(self):
        self.record_warnings('"sbcl-9.9.9-test-os": {"src/a.lisp": [1, 2], "src/b.lisp": [0, 1]}')
        for files, limited in (({"src/a.lisp": (2, 1)}, "1 to 2 warnings"),
                               ({"src/a.lisp": (0, 4)}, "2 to 4 style-warnings")):
            with self.subTest(files=files):
                self.warnings(files)
                result, tallies = self.check("--quick")
                self.assertEqual(result.returncode, 1)
                self.assertEqual(len(tallies), 5)
                ratchet = self.ratchet(result)
                self.assertEqual(ratchet["status"], "fail")
                self.assertEqual(ratchet["limit"], [1, 3])
                self.assertIn(limited, result.stderr)
                self.assertIn("warning src/a.lisp:1 in DEFUN F: message 0", result.stderr)
                self.assertNotIn("src/b.lisp", result.stderr)

    def test_warning_count_fall_asks_for_a_lower_baseline(self):
        self.record_warnings('"sbcl-9.9.9-test-os": {"src/a.lisp": [2, 2]}')
        result, _ = self.check("--quick")
        self.assertEqual(result.returncode, 0, result.stderr)
        ratchet = self.ratchet(result)
        self.assertEqual(ratchet["status"], "pass")
        self.assertIn("lower the baseline", ratchet["reason"])

    def test_missing_warning_count_fails(self):
        (self.root / "warnings.out").write_text("src/a.lisp: 1 warnings, 0 style-warnings\n")
        result, tallies = self.check("--quick")
        self.assertEqual(result.returncode, 1)
        self.assertEqual(self.ratchet(result)["status"], "fail")
        self.assertEqual(len(tallies), 5)

    def test_warnings_are_counted_only_on_sbcl(self):
        self.record_warnings('"sbcl-9.9.9-test-os": {"src/a.lisp": [0, 0]}')
        result, _ = self.check("--quick", "--lisp", "ecl")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(self.ratchet(result)["status"], "skip")

    def test_rejects_tracked_home_paths(self):
        subprocess.run(["git", "init", "--quiet", self.root], check=True, timeout=5)
        tracked = self.root / "portable.md"
        untracked = self.root / "personal.md"
        tracked.write_text("relative to the working directory\n")
        untracked.write_text("/".join(("", "Users", "someone", "notes")) + "\n")
        subprocess.run(["git", "-C", self.root, "add", tracked.name], check=True, timeout=5)
        result, tallies = self.check("--quick")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(len(tallies), 5)
        absolute = "/".join(("", "home", "someone", ""))
        tracked.write_text(absolute + "project\n")
        result, tallies = self.check("--quick")
        self.assertEqual(result.returncode, 1)
        self.assertIn(f"{tracked.name}:1:{absolute}", result.stderr)
        self.assertNotIn(untracked.name, result.stderr)
        self.assertEqual(tallies, [])

    def test_missing_tally_and_hidden_failures(self):
        self.runner("r5rs").write_text("")
        self.runner("r7rs").write_text("R7RS: 978 of 978 tests passed (1 forms raised errors, 0 unreadable).\n")
        self.runner("interop").write_text("Interop: 16 of 17 tests passed.\n")
        result, tallies = self.check("--quick")
        self.assertEqual(result.returncode, 1)
        failed = {t["suite"]: t["reason"] for t in tallies if t["status"] == "fail"}
        self.assertIn("reader or evaluator errors", failed["r7rs"])
        self.assertIn("missing suite tally", failed["r5rs"])
        self.assertIn("1 failures", failed["interop"])

    def test_work_directory_cannot_escape_checkout(self):
        (self.root / "build").symlink_to(SCRATCH_ROOT, target_is_directory=True)
        result, tallies = self.check("--quick")
        self.assertEqual(result.returncode, 2)
        self.assertIn("must resolve inside the checkout", result.stderr)
        self.assertEqual(tallies, [])

    def test_full_refuses_a_symlink_as_its_cli_lock(self):
        work = self.root / "build/check"
        work.mkdir(parents=True)
        with tempfile.TemporaryDirectory(dir=SCRATCH_ROOT) as sibling:
            outside = Path(sibling) / "keep"
            outside.write_text("preserve\n")
            (work / "cli.lock").symlink_to(outside)
            result, tallies = self.check("--full")
            self.assertEqual(result.returncode, 1)
            for entry in tallies[-3:]:
                self.assertEqual(entry["status"], "fail")
                self.assertIn("could not open build/check/cli.lock", entry["reason"])
            self.assertEqual(outside.read_text(), "preserve\n")

    def test_full_adds_cli_srfi_and_differential_suites(self):
        (self.root / "contrib/cli").mkdir(parents=True)
        make = self.root / "bin/make"
        make.write_text('#!/bin/sh\n[ "$#" = 2 ] && [ "$1" = -C ] && [ "$2" = contrib/cli ]\n')
        make.chmod(0o755)
        (self.root / "contrib/cli/test.sh").write_text('echo "51 of 51 CLI tests passed"\n')
        (self.root / "tests/run-srfi-tests.sh").write_text('echo "SRFIs: all 130 test programs passed"\n')
        (self.root / "tests/fuzz").mkdir()
        (self.root / "tests/fuzz/difftest.py").write_text(
            'import sys\n'
            'assert sys.argv[sys.argv.index("--seed") + 1] == "42"\n'
            'assert sys.argv[sys.argv.index("--count") + 1] == "8"\n'
            'assert sys.argv[sys.argv.index("--oracles") + 1] == "chez,chibi,racket"\n'
            'assert {"O0", "O2"} <= set(sys.argv[sys.argv.index("--configs") + 1].split(","))\n'
            'print("0 of 8 programs differed")\n'
        )
        result, tallies = self.check("--full")
        self.assertEqual(result.returncode, 0, result.stderr)
        passed = {t["suite"]: t["passed"] for t in tallies}
        self.assertEqual(passed["optimizer"], 17)
        self.assertEqual(passed["cli"], 51)
        self.assertEqual(passed["srfi-programs"], 130)
        self.assertEqual(passed["difftest"], 8)


if __name__ == "__main__":
    unittest.main()
