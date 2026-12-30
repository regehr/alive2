#!/usr/bin/env -S uv run --script
# /// script
# requires-python = "==3.12.*"
# dependencies = []
# ///
"""Run Alive2's opt plugin over LLVM's Transforms tests and save the results.

This runs the equivalent of

  llvm-lit -s "-Dopt=<alive2-build>/opt-alive.sh -tv-disable-undef-input" \
      <llvm-src>/test/Transforms

and writes, into the output directory:

  results.json   lit's raw JSON results
  lit.log        lit's console output
  run.json       how the run was configured: commits, flags, timing, host
  alive2-reports/
                 Alive2's reports for the tests that didn't pass, copied
                 out of the Alive2 build's shared report directory

Turn the output directory into a report with transforms-report.py.

Paths are discovered where possible:
  * the Alive2 build directory defaults to <this repo>/build;
  * the LLVM build directory comes from LLVM_DIR in Alive2's CMakeCache.txt;
  * llvm-lit is <llvm-build>/bin/llvm-lit;
  * the LLVM source tree comes from CMAKE_HOME_DIRECTORY in LLVM's
    CMakeCache.txt.
Any of these can be overridden on the command line.  The output directory is
always required.

Flags for the Alive2 plugin and for lit are each given as one string, split
like a shell command line.  Attach the string with "=", since it starts with
a dash:

  scripts/transforms-run.py -o out/ \
      --tv-args="-tv-disable-undef-input -tv-smt-to=60000" \
      --lit-args="--timeout=600"

lit runs under the same Python interpreter as this script.  Some Python
versions hang in lit, so the script pins Python 3.12 through its uv header;
just run it directly:

  scripts/transforms-run.py -o out/
"""

import argparse
import datetime
import json
import os
import platform
import re
import shlex
import shutil
import subprocess
import sys
import time
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parent.parent

# lit truncates each command's output to 10 KB by default, which can lose the
# crash messages and report names that transforms-report.py looks for.
LIT_OUTPUT_LIMIT = 100_000


def die(msg):
    sys.exit(f"error: {msg}")


def read_cmake_cache(build_dir, var):
    """Return the value of `var` from build_dir/CMakeCache.txt, or None."""
    cache = Path(build_dir) / "CMakeCache.txt"
    if not cache.is_file():
        return None
    prefix = var + ":"
    for line in cache.read_text(errors="replace").splitlines():
        if line.startswith(prefix) and "=" in line:
            return line.split("=", 1)[1].strip()
    return None


def git_commit(path):
    """Return {'hash', 'date', 'dirty'} for the git checkout containing path,
    or None.  'dirty' is true when tracked files have uncommitted changes."""
    def git(*cmd):
        return subprocess.run(["git", "-C", str(path), *cmd],
                              capture_output=True, text=True,
                              check=True).stdout
    try:
        out = git("log", "-1", "--format=%H %cs").split()
        if len(out) != 2:
            return None
        dirty = bool(git("status", "--porcelain", "--untracked-files=no")
                     .strip())
        return {"hash": out[0], "date": out[1], "dirty": dirty}
    except (OSError, subprocess.CalledProcessError):
        return None


def discover(args):
    """Fill in any paths not given on the command line; validate them all."""
    if args.alive2_build is None:
        args.alive2_build = REPO_ROOT / "build"
    args.alive2_build = args.alive2_build.resolve()
    opt_alive = args.alive2_build / "opt-alive.sh"
    if not opt_alive.is_file():
        die(f"{opt_alive} not found; pass --alive2-build")
    args.opt_alive = opt_alive

    # The Alive2 source tree the build came from; it need not be this repo.
    src = read_cmake_cache(args.alive2_build, "CMAKE_HOME_DIRECTORY")
    args.alive2_src = Path(src) if src else REPO_ROOT

    if args.llvm_build is None:
        llvm_dir = read_cmake_cache(args.alive2_build, "LLVM_DIR")
        if not llvm_dir:
            die("could not find LLVM_DIR in Alive2's CMakeCache.txt; "
                "pass --llvm-build")
        # LLVM_DIR is <llvm-build>/lib/cmake/llvm
        args.llvm_build = Path(llvm_dir).parent.parent.parent
    args.llvm_build = args.llvm_build.resolve()

    if args.llvm_lit is None:
        args.llvm_lit = args.llvm_build / "bin" / "llvm-lit"
    if not args.llvm_lit.is_file():
        die(f"{args.llvm_lit} not found; pass --llvm-lit")

    if args.llvm_src is None:
        src = read_cmake_cache(args.llvm_build, "CMAKE_HOME_DIRECTORY")
        if not src:
            die("could not find the LLVM source tree from LLVM's "
                "CMakeCache.txt; pass --llvm-src")
        args.llvm_src = Path(src)
    args.llvm_src = args.llvm_src.resolve()

    if not args.tests:
        args.tests = [args.llvm_src / "test" / "Transforms"]
    args.tests = [t.resolve() for t in args.tests]
    for t in args.tests:
        if not t.exists():
            die(f"test path {t} does not exist")


def run_lit(args):
    """Run lit, teeing its output to lit.log.  Returns (cmd, elapsed, status)."""
    results_json = args.output / "results.json"
    # Remove results left by an earlier run into the same directory, so they
    # can't be mistaken for, or mixed up with, the results of this one.
    results_json.unlink(missing_ok=True)
    (args.output / "run.json").unlink(missing_ok=True)
    shutil.rmtree(args.output / "alive2-reports", ignore_errors=True)
    opt = shlex.join([str(args.opt_alive)] + args.tv_args)
    cmd = [sys.executable, str(args.llvm_lit), "-s",
           f"-Dopt={opt}", f"-Doutput_limit={LIT_OUTPUT_LIMIT}",
           "-o", str(results_json)]
    if args.jobs:
        cmd += ["-j", str(args.jobs)]
    cmd += args.lit_args
    cmd += [str(t) for t in args.tests]

    print("running:", " ".join(cmd), flush=True)
    start = time.monotonic()
    with open(args.output / "lit.log", "w") as log:
        proc = subprocess.Popen(cmd, stdout=subprocess.PIPE,
                                stderr=subprocess.STDOUT, text=True,
                                errors="replace")
        for line in proc.stdout:
            sys.stdout.write(line)
            log.write(line)
        proc.wait()
    elapsed = time.monotonic() - start

    if not results_json.is_file():
        die(f"lit exited with status {proc.returncode} and wrote no results; "
            f"see {args.output / 'lit.log'}")
    return cmd, elapsed, proc.returncode


def save_reports(args):
    """Copy the Alive2 reports of tests that didn't pass into the output
    directory.  The Alive2 build writes every run's reports into one shared
    directory, so they would otherwise be lost or mixed up with later runs.
    Returns the number of reports copied."""
    with open(args.output / "results.json") as f:
        results = json.load(f)
    dest = args.output / "alive2-reports"
    copied = 0
    for test in results.get("tests", []):
        if test.get("code") in ("PASS", "XFAIL", "UNSUPPORTED"):
            continue
        for path in re.findall(r'Report written to "([^"]+)"',
                               test.get("output", "")):
            src = Path(path)
            if src.is_file():
                dest.mkdir(exist_ok=True)
                shutil.copy2(src, dest / src.name)
                copied += 1
    return copied


def main():
    p = argparse.ArgumentParser(
        description=__doc__.split("\n\n")[0],
        formatter_class=argparse.RawDescriptionHelpFormatter,
        epilog="Paths not given are discovered; see the top of this script.")
    p.add_argument("-o", "--output", type=Path, required=True,
                   help="directory to write results into (created if needed)")
    p.add_argument("--alive2-build", type=Path,
                   help="Alive2 build directory (default: <repo>/build)")
    p.add_argument("--llvm-build", type=Path,
                   help="LLVM build directory (default: from Alive2's "
                        "CMakeCache.txt)")
    p.add_argument("--llvm-lit", type=Path,
                   help="llvm-lit script (default: <llvm-build>/bin/llvm-lit)")
    p.add_argument("--llvm-src", type=Path,
                   help="LLVM source tree, the 'llvm' directory (default: "
                        "from LLVM's CMakeCache.txt)")
    p.add_argument("-j", "--jobs", type=int,
                   help="number of lit workers (default: lit's)")
    p.add_argument("--tv-args", default="-tv-disable-undef-input",
                   metavar="FLAGS",
                   help="flags for the Alive2 plugin, as one shell-style "
                        "string; write --tv-args=FLAGS (default: "
                        "%(default)s)")
    p.add_argument("--lit-args", default="", metavar="ARGS",
                   help="extra arguments for lit, as one shell-style "
                        "string; write --lit-args=ARGS")
    p.add_argument("tests", nargs="*", type=Path,
                   help="test files or directories (default: "
                        "<llvm-src>/test/Transforms)")
    args = p.parse_args()
    args.tv_args = shlex.split(args.tv_args)
    args.lit_args = shlex.split(args.lit_args)

    discover(args)
    args.output.mkdir(parents=True, exist_ok=True)
    started = datetime.datetime.now().astimezone()

    # Record the state of the checkouts before running: a run takes a long
    # time, and they may move on in the meantime.
    alive2_commit = git_commit(args.alive2_src)
    llvm_commit = git_commit(args.llvm_src)
    llvm_assertions = read_cmake_cache(args.llvm_build,
                                       "LLVM_ENABLE_ASSERTIONS")

    cmd, elapsed, status = run_lit(args)
    copied = save_reports(args)
    print(f"saved {copied} Alive2 reports")

    # Record everything the report needs that can't be recovered later.
    # Test paths are shown relative to the llvm-project checkout, e.g.
    # llvm/test/Transforms/InstCombine.
    project = args.llvm_src.parent

    def rel_test(t):
        return (os.path.relpath(t, project)
                if t.is_relative_to(project) else str(t))

    run = {
        "started": started.isoformat(timespec="seconds"),
        "elapsed_seconds": round(elapsed, 1),
        "alive2_commit": alive2_commit,
        "llvm_commit": llvm_commit,
        "llvm_assertions": llvm_assertions,
        "tv_args": args.tv_args,
        "llvm_src": str(args.llvm_src),
        "tests": [rel_test(t) for t in args.tests],
        "host": {"system": platform.system(), "machine": platform.machine(),
                 "cpus": os.cpu_count()},
        "lit_command": cmd,
        "lit_status": status,
    }
    with open(args.output / "run.json", "w") as f:
        json.dump(run, f, indent=2)
        f.write("\n")

    print(f"\nresults written to {args.output}")

    # lit exits 1 when tests fail; that's an expected outcome here.  Any other
    # nonzero status means lit itself had trouble, so the results are suspect.
    if status not in (0, 1):
        die(f"lit exited with status {status}, so the results may be "
            f"incomplete; see {args.output / 'lit.log'}")


if __name__ == "__main__":
    main()
