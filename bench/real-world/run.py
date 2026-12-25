#!/usr/bin/env python3
"""Real programs, on quasischeme and on the system each was written for.

programs.toml lists them: a repository pinned to a commit (or an archive
pinned by its SHA-256), how to prepare a copy, and one command per system.
This fetches them, runs them and compares:

  run.py fetch   [NAME ...]   clone each at its commit, make a working copy
  run.py run     [NAME ...]   run them; results go to results.json
  run.py table                the results as a Markdown table

Three results are kept apart: whether the program loads, whether what it
prints is what its own system prints, and how long it takes.  A driver
(drivers/) writes "@@ load MS" and "@@ run MS" on standard error, so that
loading (which is mostly compiling, where nothing is cached) and running are
timed apart from starting up.

"first" is one run with the program's code in no cache: a system that keeps
compiled code compiles it then.  The others are the best of --count runs
after it, the systems taking turns, since a machine's speed drifts.

Environment: QUASISCHEME, CHEZ, GUILE, RACKET name the commands (default:
bin/quasischeme here, and scheme, guile, racket); REAL_WORLD_DIR is where
programs, copies and caches go (default build/real-world); PLTCOLLECTS_RACKET
is a PLTCOLLECTS value for Racket itself.  Programs are other people's code:
run them where that is all right.
"""
import argparse, hashlib, json, os, re, shutil, subprocess, sys, tempfile, time, tomllib, urllib.request
from pathlib import Path

HERE = Path(__file__).resolve().parent
ROOT = HERE.parent.parent
WORK = Path(os.environ.get("REAL_WORLD_DIR", ROOT / "build/real-world")).resolve()
RESULTS = HERE / "results.json"
COMMANDS = {
    "qs": os.environ.get("QUASISCHEME", str(ROOT / "bin/quasischeme")),
    "chez": os.environ.get("CHEZ", "scheme"),
    "guile": os.environ.get("GUILE", "guile"),
    "racket": os.environ.get("RACKET", "racket"),
}
TIMING = re.compile(r"^@@ (\w+) ([0-9.e+-]+)\s*$", re.M)


def programs(names):
    with open(HERE / "programs.toml", "rb") as f:
        all_ = tomllib.load(f)["program"]
    known = {p["name"] for p in all_}
    for n in names:
        if n not in known:
            sys.exit(f"no program named {n}")
    return [p for p in all_ if not names or p["name"] in names]


def sh(command, cwd, env=None):
    subprocess.run(["sh", "-ec", command], cwd=cwd, env=env, check=True)


def unpack(url, sha256, into):
    """The files of the tar file at URL, which SHA256 pins."""
    data = urllib.request.urlopen(url, timeout=120).read()
    if hashlib.sha256(data).hexdigest() != sha256:
        raise SystemExit(f"{url}: not the file that was pinned")
    with tempfile.NamedTemporaryFile() as f:
        f.write(data)
        f.flush()
        sh(f"tar xf {f.name} --strip-components=1", into)


def fetch(p):
    """Its repository at its commit in src/, and a prepared copy in work/."""
    copy = WORK / "work" / p["name"]
    if copy.exists():
        return copy
    copy.parent.mkdir(parents=True, exist_ok=True)
    part = copy.with_suffix(".part")
    shutil.rmtree(part, ignore_errors=True)
    part.mkdir()
    if "archive" in p:
        unpack(*p["archive"], part)
    own = [(p["repo"], p["commit"], ".")] if "repo" in p else []
    for repo, commit, into in own + [tuple(x) for x in p.get("also", [])]:
        src = WORK / "src" / f"{repo.replace('/', '_')}@{commit[:12]}"
        if not src.exists():
            src.mkdir(parents=True)
            try:
                sh(f"git init -q && git remote add origin https://github.com/{repo}"
                   f" && git fetch -q --depth 1 origin {commit} && git checkout -q FETCH_HEAD", src)
            except subprocess.CalledProcessError:
                shutil.rmtree(src)
                raise
        shutil.copytree(src, part / into, symlinks=True, dirs_exist_ok=True,
                        ignore=shutil.ignore_patterns(".git"))
    if "prepare" in p:
        sh(p["prepare"], part, dict(os.environ, DRIVERS=str(HERE / "drivers")))
    part.rename(copy)
    return copy


def environment(system, cache):
    env = dict(os.environ, XDG_CACHE_HOME=str(cache), LC_ALL="C.UTF-8", LANG="C.UTF-8",
               TMPDIR=str(cache / "tmp"))
    (cache / "tmp").mkdir(parents=True, exist_ok=True)
    env.pop("PLTCOLLECTS", None)
    if system == "qs":
        env["QUASISCHEME_LIBRARY_CACHE_DIRECTORY"] = str(cache / "qslib")
        env["QUASISCHEME_GUILE_CACHE_DIRECTORY"] = str(cache / "qsguile")
    if system == "racket":
        env["PLTCOMPILEDROOTS"] = str(cache / "racket") + ":"
        if "PLTCOLLECTS_RACKET" in os.environ:
            env["PLTCOLLECTS"] = os.environ["PLTCOLLECTS_RACKET"]
    return env


def once(p, system, copy, cache, limit):
    command = p["run"][system].format(drivers=HERE / "drivers", cache=cache, **COMMANDS)
    out, err = cache / "out.txt", cache / "err.txt"
    cache.mkdir(parents=True, exist_ok=True)
    env = environment(system, cache)
    for made in p.get("clean", []):  # what an earlier run left behind
        shutil.rmtree(copy / p.get("dir", ".") / made, ignore_errors=True)
    start = time.monotonic()
    with open(out, "wb") as o, open(err, "wb") as e:
        proc = subprocess.Popen(["sh", "-c", "exec " + command], cwd=copy / p.get("dir", "."), env=env,
                                stdin=subprocess.DEVNULL, stdout=o, stderr=e, start_new_session=True)
        status = None
        while status is None:
            pid, code, usage = os.wait4(proc.pid, os.WNOHANG)
            if pid:
                status = os.waitstatus_to_exitcode(code)
            elif time.monotonic() - start > limit:
                os.killpg(proc.pid, 9)
                os.wait4(proc.pid, 0)
                return {"status": "time limit", "total": limit * 1000.0}, b"", b""
            else:
                time.sleep(0.002)
    r = {"status": "ok" if status == p.get("exit", 0) else f"exit {status}",
         "total": round((time.monotonic() - start) * 1000, 1),
         "memory_mb": round(usage.ru_maxrss / 1024)}
    text, errors = out.read_bytes(), err.read_bytes()
    for name, ms in TIMING.findall(errors.decode("utf-8", "replace")):
        r[name] = round(r.get(name, 0) + float(ms), 1)
    return r, text, errors


def normal(p, text):
    """What it printed, less what may differ (times, addresses, gensyms)."""
    s = text.decode("utf-8", "replace")
    for pattern, new in p.get("ignore", []):
        s = re.sub(pattern, new, s, flags=re.M)
    return s


def run(p, count, limit):
    copy = fetch(p)
    # the program's own system first: what the others are compared with
    systems = [p["own"]] + [s for s in p["run"] if s != p["own"]]
    base = WORK / "base-cache"
    texts, record = {}, {}
    for system in systems:
        cache = WORK / "cache" / p["name"] / system
        shutil.rmtree(cache, ignore_errors=True)
        cache.parent.mkdir(parents=True, exist_ok=True)
        # Racket's own libraries, compiled before (docs/real-world.md)
        if p["own"] == "racket" and (base / system).exists():
            subprocess.run(["cp", "-al", str(base / system), str(cache)])
        r, text, errors = once(p, system, copy, cache, limit)
        texts[system] = normal(p, text)
        record[system] = {"first": r}
        if r["status"] != "ok":
            message = (errors + text).decode("utf-8", "replace").strip()
            for place in (str(ROOT), str(WORK)):
                message = message.replace(place, "")
            message = re.sub(r"/home/[^/\s]+/", "/", message)
            record[system]["error"] = message[-600:]
    # a program that ends with a failure of its own tests is still timed
    alive = [s for s in systems if record[s]["first"]["status"] != "time limit"]
    for _ in range(count):
        for system in alive:
            r, text, _errors = once(p, system, copy, WORK / "cache" / p["name"] / system, limit)
            for k, v in r.items():
                if isinstance(v, (int, float)):
                    best = record[system].setdefault("best", {})
                    best[k] = min(best.get(k, v), v)
    for system in systems[1:]:
        same = texts[system] == texts[systems[0]]
        record[system]["same_output"] = same
        if not same:
            (WORK / "cache" / p["name"] / "own.txt").write_text(texts[systems[0]])
            (WORK / "cache" / p["name"] / f"{system}.txt").write_text(texts[system])
    return record


def summary(p, record):
    own, qs = record[p["own"]], record.get("qs")
    def t(r, k):
        v = r.get("best", r["first"]).get(k)
        return "-" if v is None else f"{v:.0f}"
    line = f"{p['name']:22} {p['own']:7}"
    for r in (own, qs):
        line += f" | {r['first']['status']:10} first {r['first']['total']:8.0f}" \
                f" load {t(r,'load'):>7} run {t(r,'run'):>7} total {t(r,'total'):>7}"
    return line + (" | same" if qs.get("same_output") else " | OUTPUT DIFFERS")


def table():
    results = json.loads(RESULTS.read_text())
    known = {p["name"]: p for p in programs([])}
    print("| program | own system | works | run, ms (own / here) | ratio | load, ms (own / here) | first run, s (own / here) |")
    print("|---|---|---|---:|---:|---:|---:|")
    def f(v, d=0):
        return "" if v is None else f"{v:,.{d}f}"
    for name in [n for n in known if n in results]:
        r = results[name]
        own, qs = r["record"][r["own"]], r["record"]["qs"]
        works = "yes" if qs["first"]["status"] == "ok" and qs["same_output"] else \
                "output differs" if qs["first"]["status"] == "ok" else qs["first"]["status"]
        works = known[name].get("note", works)
        o, q = own.get("best", own["first"]), qs.get("best", qs["first"])
        k = "run" if o.get("run") is not None else "total"
        ratio = f"{q[k] / o[k]:.2f}" if q.get(k) and qs["first"]["status"] != "time limit" else ""
        print(f"| {name} | {r['own']} | {works} | {f(o.get(k))} / {f(q.get(k))} | {ratio} |"
              f" {f(o.get('load'))} / {f(q.get('load'))} |"
              f" {f(own['first']['total'] / 1000, 1)} / {f(qs['first']['total'] / 1000, 1)} |")


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("action", choices=["fetch", "run", "table"])
    ap.add_argument("names", nargs="*")
    ap.add_argument("--count", type=int, default=3)
    ap.add_argument("--limit", type=float, default=300, help="seconds a run may take")
    a = ap.parse_args()
    if a.action == "table":
        return table()
    for p in programs(a.names):
        if a.action == "fetch":
            print(p["name"], fetch(p), flush=True)
            continue
        record = run(p, a.count, a.limit)
        print(summary(p, record), flush=True)
        results = json.loads(RESULTS.read_text()) if RESULTS.exists() else {}
        results[p["name"]] = {"own": p["own"], "commit": p.get("commit") or p["archive"][1], "record": record}
        RESULTS.write_text(json.dumps(results, indent=1, sort_keys=True) + "\n")


main()
