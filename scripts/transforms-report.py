#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.9"
# dependencies = ["pygments"]
# ///
"""Turn the results of transforms-run.py into an HTML and Markdown report.

Reads results.json and run.json from the results directory, plus the Alive2
reports that transforms-run.py saved into alive2-reports/, and writes:

  index.html    the report, with syntax-colored LLVM IR
  report.md     the same report as Markdown

The report goes into the results directory unless -o names another one.

  scripts/transforms-report.py out/

For each failing test the report shows Alive2's verdict, including its
counterexample, and the LLVM IR involved: the function as it appears in the
test file, and the source and target of the transformation that Alive2
rejected.  Tests where opt crashed show the crash message instead, and the function
opt was working on when it is known.  Each failure comes with a shell command
that reproduces it, using the same builds of LLVM and Alive2.
"""

import argparse
import collections
import datetime
import html
import json
import re
import shlex
import sys
from pathlib import Path

from pygments import highlight
from pygments.formatters import HtmlFormatter
from pygments.lexer import inherit
from pygments.lexers import LlvmLexer
from pygments.token import Error, Keyword, Name, Text

TITLE = "Alive2 on LLVM's Transforms tests"

# lit result codes in display order, with descriptions.  Codes lit reports
# that are not listed here are still shown, after these.
RESULT_CODES = [
    ("PASS", "Passed (no unsoundness reported)"),
    ("FAIL", "Failed"),
    ("TIMEOUT", "Timed out"),
    ("UNRESOLVED", "Unresolved"),
    ("XFAIL", "Expectedly failed"),
    ("XPASS", "Unexpectedly passed"),
    ("UNSUPPORTED", "Unsupported"),
    ("FLAKYPASS", "Passed with retry"),
]

# What a pass does and doesn't mean; shown below the table of results.
PASS_NOTE = ("A pass does not mean that everything in the test was verified: "
             "it includes tests where Alive2 timed out, did not support the "
             "IR, or was not run because it does not support the pass.")

# Explains the variables in the commands; shown above the failures.
REPRO_NOTE = ("To run the commands that reproduce these failures, set "
              "ALIVE_DIR to the Alive2 source directory and LLVM_DIR to the "
              "llvm-project directory.")

# lit codes for tests that were filtered out; these are left out of the report.
NOT_RUN_CODES = {"EXCLUDED", "SKIPPED"}

# Shown even when zero, so a clean run says so explicitly.
ALWAYS_SHOWN = {"PASS", "FAIL", "TIMEOUT"}

# lit codes that count as a problem worth showing in detail.
PROBLEM_CODES = {"FAIL", "TIMEOUT", "UNRESOLVED", "XPASS"}

# Kinds of failure, in display order.
KIND_UNSOUND = "Alive2 rejected a transformation"
KIND_CRASH = "opt crashed"
KIND_TIMEOUT = "Timed out"
KIND_MEMORY = "Killed, probably for exceeding the memory limit"
KIND_OTHER = "Other failure"
KINDS = [KIND_UNSOUND, KIND_CRASH, KIND_TIMEOUT, KIND_MEMORY, KIND_OTHER]

# Alive2 errors whose failures are listed first, in this order.  Failures with
# other errors follow, grouped by error.
FIRST_ERRORS = ["Value mismatch", "Mismatch in memory"]

SEPARATOR = "-" * 40
ABORT_LINE = "Alive2: Transform doesn't verify; aborting!"
REPORT_RE = re.compile(r'Report written to "([^"]+)"')


def die(msg):
    sys.exit(f"error: {msg}")


def load_json(path):
    try:
        with open(path) as f:
            return json.load(f)
    except FileNotFoundError:
        die(f"{path} not found; is this a transforms-run.py output "
            "directory?")
    except json.JSONDecodeError as e:
        die(f"{path} is not valid JSON: {e}")


def slug(text):
    """Turn text into something that can be used as an HTML id."""
    return re.sub(r"[^A-Za-z0-9]+", "-", text).strip("-")


def format_duration(seconds):
    seconds = int(round(seconds))
    h, rem = divmod(seconds, 3600)
    m, s = divmod(rem, 60)
    return f"{h}h {m:02d}m {s:02d}s" if h else f"{m}m {s:02d}s"


def format_commit(commit):
    if not commit:
        return "unknown"
    dirty = ", uncommitted changes" if commit.get("dirty") else ""
    return f"{commit['hash'][:12]} ({commit['date']}{dirty})"


# --- Working out what went wrong -------------------------------------------

class Failure:
    """One test that didn't pass, and what we could learn about why."""

    def __init__(self, test, rel_path):
        self.name = rel_path          # e.g. Transforms/InstCombine/foo.ll
        self.code = test["code"]
        self.output = test.get("output", "")
        self.kind = KIND_OTHER
        self.error = ""               # one-line summary, e.g. Value mismatch
        self.pass_name = None
        self.function = None
        self.src_ir = None            # Alive2's printing of the source...
        self.tgt_ir = None            # ...and the target
        self.verdict = None           # Alive2's verdict and counterexample
        self.test_ir = None           # the function from the test file
        self.crash = None             # crash message from opt
        self.report_name = None
        self.repro = None             # shell command that reproduces this

    @property
    def anchor(self):
        return "t-" + slug(self.name)


def failure_order(f):
    """Sort key for failures: by kind, then by error, then by test name."""
    rank = (FIRST_ERRORS.index(f.error) if f.error in FIRST_ERRORS
            else len(FIRST_ERRORS))
    return KINDS.index(f.kind), rank, f.error, f.name


def split_test_name(name):
    """'LLVM :: Transforms/X/y.ll' -> 'Transforms/X/y.ll'."""
    return name.split(" :: ", 1)[1] if " :: " in name else name


def find_report(path_str, results_dir):
    """Locate an Alive2 report, preferring the one in the results directory,
    which may have been moved since the run."""
    saved = results_dir / "alive2-reports" / Path(path_str).name
    if saved.is_file():
        return saved
    p = Path(path_str)
    return p if p.is_file() else None


def parse_rejection(report_text):
    """Find the transformation Alive2 rejected in a report.

    A report is a sequence of transformations, each introduced by a line of
    dashes, holding the source function, "=>", the target function, then the
    verdict.  With -tv-exit-on-error, opt stops after the first unsound one
    and prints ABORT_LINE.  Returns a dict, or None if nothing was rejected.
    """
    lines = report_text.splitlines()
    try:
        abort = max(i for i, l in enumerate(lines) if l == ABORT_LINE)
    except ValueError:
        return None
    verdict_at = None
    for i in range(abort, -1, -1):
        if lines[i].startswith("Transformation doesn't verify!"):
            verdict_at = i
            break
    if verdict_at is None:
        return None
    start = 0
    for i in range(verdict_at, -1, -1):
        if lines[i] == SEPARATOR:
            start = i + 1
            break

    ir = lines[start:verdict_at]
    if "=>" in ir:
        k = ir.index("=>")
        src, tgt = ir[:k], ir[k + 1:]
    else:
        src, tgt = ir, []

    # The verdict runs until the "Pass:" line that follows it.
    end = abort
    pass_name = None
    for i in range(verdict_at, abort):
        if lines[i].startswith("Pass: "):
            end = i
            pass_name = lines[i][len("Pass: "):].strip()
            break
    verdict = "\n".join(lines[verdict_at:end]).rstrip()
    error = next((l[len("ERROR: "):] for l in lines[verdict_at:end]
                  if l.startswith("ERROR: ")), "")

    function = None
    for l in src:
        m = re.match(r'define .*?@("[^"]+"|[^\s(]+)\(', l)
        if m:
            function = m.group(1)
            break

    return {"src": "\n".join(src).strip("\n"),
            "tgt": "\n".join(tgt).strip("\n"),
            "verdict": verdict, "error": error, "pass": pass_name,
            "function": function}


def extract_crash(output):
    """Pull the interesting part of a crash out of lit's output: the lines
    of opt's stderr before the stack trace, plus what it was running."""
    raw = output.splitlines()
    for i, l in enumerate(raw):
        m = re.match(r"# \| (\s*\d+: )?Stack dump:\s*$", l)
        if m:
            break
    else:
        return None
    # lit draws a box around each command's stderr; the crash message is
    # what the box holds before the stack dump.
    start, end = i, i
    while start > 0 and raw[start - 1].startswith("# | "):
        start -= 1
    while end < len(raw) and raw[end].startswith("# | "):
        end += 1
    lines = [l[4:] for l in raw[start:end]]
    dump = i - start
    if m.group(1):
        # opt's stderr was piped into FileCheck, and this is FileCheck's dump
        # of its input.  Keep only the numbered lines, which hold the input;
        # the others are FileCheck's own messages and annotations.
        numbered = [re.match(r"\s*\d+: (.*)", l) for l in lines]
        dump = sum(1 for n in numbered[:dump] if n)
        lines = [n.group(1).rstrip() for n in numbered if n]
    msg = [l for l in lines[:dump] if not l.startswith("PLEASE")]
    context = []
    for l in lines[dump + 1:]:
        # LLVM prints a tab after the number; FileCheck's dump has a space.
        m = re.match(r"\d+\.\s(.*)", l)
        if not m:
            break
        if not m.group(1).startswith("Program arguments"):
            context.append(m.group(1))
    return "\n".join(msg + context).strip()


def find_test_file(rel_path, run, output):
    """The absolute path of a test, from run.json or from lit's output."""
    if run.get("llvm_src"):
        p = Path(run["llvm_src"]) / "test" / rel_path
        if p.is_file():
            return p
    suffix = "/test/" + rel_path
    for tok in output.split():
        if tok.endswith(suffix) and Path(tok).is_file():
            return Path(tok)
    return None


def extract_function(text, name):
    """The definition of function `name` in an .ll file, with comment-only
    lines (such as FileCheck lines) dropped."""
    lines = text.splitlines()
    pat = re.compile(r"define\b.*@" + re.escape(name) + r"\(")
    for i, l in enumerate(lines):
        if pat.match(l):
            if re.search(r"\}\s*(;.*)?$", l):
                return l          # the whole function is on one line
            out = []
            for l2 in lines[i:]:
                if l2.lstrip().startswith(";"):
                    continue
                out.append(l2)
                if l2.startswith("}"):
                    return "\n".join(out)
            return "\n".join(out)
    return None


def split_pipeline(cmd):
    """Split a shell command at the pipes that aren't quoted, and collapse the
    white space that isn't quoted."""
    stages = [""]
    for tok in re.findall(r"""'[^']*'|"(?:\\.|[^"\\])*"|\\.|\|\||\||\s+|."""
                          r"""[^\s'"\\|]*""", cmd):
        if tok == "|":
            stages.append("")
        else:
            stages[-1] += " " if tok.isspace() else tok
    return [s.strip() for s in stages]


def use_dir_variables(cmd, run):
    """Replace the Alive2 and LLVM directories in a shell command with
    $ALIVE_DIR and $LLVM_DIR, except in single quotes, where the shell
    wouldn't expand them."""
    dirs = {str(Path(__file__).resolve().parent.parent): "$ALIVE_DIR"}
    if run.get("llvm_src"):
        dirs[str(Path(run["llvm_src"]).parent)] = "$LLVM_DIR"
    pat = re.compile(r"'[^']*'|(?<![\w./-])("
                     + "|".join(re.escape(d) for d in
                                sorted(dirs, key=len, reverse=True))
                     + r")(?=/)")
    return pat.sub(lambda m: dirs[m.group(1)] if m.group(1) else m.group(0),
                   cmd)


def repro_command(f, run):
    """A shell command that reproduces a failure, or None if we can't tell.

    lit stops at the first RUN line that fails, so that's the last one in its
    output. We only need the part of its pipeline that ends with opt, or for
    other failures, with the first command that failed."""
    opt = next((a[len("-Dopt="):] for a in run.get("lit_command", [])
                if a.startswith("-Dopt=")), None)
    runs = re.findall(r"^# RUN: at line \d+\n(.+)", f.output, re.M)
    if not opt or not runs or opt not in runs[-1]:
        return None
    cmd = runs[-1]

    # transforms-run.py builds opt from the memory limiter, opt-alive.sh, its
    # options, and the directory for the reports.
    words = [w for w in shlex.split(opt)
             if not w.startswith("-tv-report-dir=")]
    if f.kind != KIND_MEMORY:
        script = next((i for i, w in enumerate(words)
                       if Path(w).name == "opt-alive.sh"), 0)
        words = words[script:]
    if f.kind == KIND_UNSOUND:
        # Print the report instead of saving it, and check only the function
        # that has the problem.
        words.append("-tv-report-dir=")
        if f.function:
            words.append("-tv-func=" + f.function.strip('"'))

    stages = split_pipeline(cmd)
    suffix = ""
    if f.kind != KIND_OTHER:
        last = next((i for i, s in enumerate(stages) if opt in s), None)
        if last is None:
            return None
        stages = stages[:last + 1]
        stages[last] = re.sub(r"^not (--crash )?", "", stages[last])
    else:
        # lit knows where to find this LLVM tool, but the user's shell doesn't.
        m = re.search(r"(\S+/)FileCheck\b", cmd)
        if m:
            stages = [re.sub(r"^not ", lambda _: m.group(1) + "not ", s)
                      for s in stages]
        # lit fails a test if any command in a pipeline fails, but the shell
        # only looks at the last one, so stop at the one that failed.
        ran = re.split(r"^# executed command: ",
                       f.output[f.output.rindex("# RUN: at line"):],
                       flags=re.M)[1:]
        failed = next((i for i, r in enumerate(ran)
                       if "\n# error: command failed" in r), None)
        if len(ran) == len(stages) and failed is not None:
            stages = stages[:failed + 1]
            suffix = '; echo "exit status: $?"'
    cmd = " | ".join(stages).replace(opt, shlex.join(words)) + suffix
    return use_dir_variables(cmd, run)


def analyze(test, run, results_dir):
    f = Failure(test, split_test_name(test["name"]))

    for path_str in REPORT_RE.findall(f.output):
        report = find_report(path_str, results_dir)
        if report is None:
            continue
        rej = parse_rejection(report.read_text(errors="replace"))
        if rej:
            f.kind = KIND_UNSOUND
            f.error = rej["error"]
            f.pass_name = rej["pass"]
            f.function = rej["function"]
            f.src_ir, f.tgt_ir = rej["src"], rej["tgt"]
            f.verdict = rej["verdict"]
            f.report_name = report.name
            break

    if f.kind != KIND_UNSOUND:
        crash = extract_crash(f.output)
        if crash:
            f.kind = KIND_CRASH
            f.crash = crash
            first = crash.splitlines()[0] if crash else ""
            m = re.search(r"Assertion `(.*)' failed", first)
            f.error = f"assertion `{m.group(1)}`" if m else first[:120]
            m = re.search(r'on function "([^"]+)"', crash)
            if m:
                f.function = m.group(1)
        elif f.code == "TIMEOUT" or "exit status: 124" in f.output:
            f.kind = KIND_TIMEOUT
        elif run.get("mem_limit_gb") and "exit status: 137" in f.output:
            # 137 is SIGKILL, which is how the kernel enforces the limit.
            f.kind = KIND_MEMORY

    if f.function:
        path = find_test_file(f.name, run, f.output)
        if path:
            f.test_ir = extract_function(
                path.read_text(errors="replace"), f.function)
    f.repro = repro_command(f, run)
    return f


def unsupported_reason(test, run):
    """Why lit considered a test unsupported."""
    output = test.get("output", "").strip()
    m = re.match(r"Test requires the following unavailable features: (.*)",
                 output)
    if m:
        return f"Requires missing feature: {m.group(1)}"
    m = re.match(r"Test does not support the following features and/or "
                 r"targets: (.*)", output)
    if m:
        return f"Does not support: {m.group(1)}"
    if output != "Test is unsupported":
        return output or "Unknown"
    # A lit.local.cfg disabled the whole directory, and lit doesn't say why.
    # Nearly always, it's that LLVM was built without the target.
    if run.get("llvm_src"):
        top = Path(run["llvm_src"]) / "test"
        for d in (top / split_test_name(test["name"])).parents:
            if d == top:
                break
            cfg = d / "lit.local.cfg"
            if not cfg.is_file():
                continue
            m = re.search(r"""if not ["'](\w+)["'] in config\.root\.targets:"""
                          r"""\s+config\.unsupported = True""",
                          cfg.read_text(errors="replace"))
            if m:
                return f"LLVM built without target: {m.group(1)}"
    return "Disabled by lit.local.cfg"


# --- What Alive2 doesn't support --------------------------------------------

# Shown above the tables of what Alive2 doesn't support.
ALIVE2_UNSUPPORTED_NOTE = (
    "Alive2 generally skips a function that uses one of these, which does not "
    "fail the test. The exception is captures(...), which it only ignores. "
    "Each table counts Alive2 reports, not tests: there is one report per run "
    "of opt under Alive2, and a test can run opt several times. A report is "
    "counted once for each feature that it mentions.")
APPROXIMATED = "Approximated"
APPROXIMATED_NOTE = (
    "Alive2 treats these imprecisely, and found a possible bug that it could "
    "not confirm because of that. Approximations that did not get in the way "
    "are not counted.")

# Rows shown for each category before the rest are collapsed.
UNSUPPORTED_ROWS = 20

# A suffix that LLVM adds to an overloaded intrinsic's name for a type.
MANGLED_TYPE_RE = re.compile(
    r"\.(?:(?:nxv\d+|v\d+|a\d+)*(?:[ibfp]\d+|bf16|x86_fp80|f80|ppcf128)"
    r"|isVoid|Metadata|sl?_\w*"
    r"|t(?:amdgpu|riscv|aarch64|spirv|dx|nvvm)\.[\w.]*t)$")


def count_reports(n):
    return f"{n} report" if n == 1 else f"{n} reports"


def intrinsic_name(name):
    """'llvm.masked.load.v4i32.p0' -> 'llvm.masked.load'."""
    while True:
        shorter = MANGLED_TYPE_RE.sub("", name)
        if shorter == name or shorter == "llvm":
            return name
        name = shorter


def describe_instruction(text):
    """Summarize an instruction: an intrinsic's name, or the opcode and
    whatever is likely to be the reason that it isn't supported."""
    text = re.sub(r'^%("[^"]*"|\S+) = ', "", text.strip())
    text = re.sub(r"^(tail|musttail|notail) ", "", text)
    opcode, _, rest = text.partition(" ")
    if opcode in ("call", "invoke", "callbr"):
        m = re.search(r'@("[^"]*"|[\w.$-]+)', rest)
        if re.search(r"\basm\b", rest):
            return f"{opcode} asm"
        if m and m.group(1).startswith("llvm."):
            # Alive2 cuts long instructions off, maybe in the middle of a name.
            if m.end() == len(rest):
                return m.group(1) + "..."
            return intrinsic_name(m.group(1))
    for word in ("atomic", "volatile"):
        if re.match(rf"(atomic )?{word}\b", rest):
            opcode += " " + word
    if opcode != "addrspacecast" and "addrspace(" in rest:
        opcode += ", with an address space"
    return opcode


def metadata_names(run):
    """Map the numbers of LLVM's fixed metadata kinds to their names."""
    if not run.get("llvm_src"):
        return {}
    path = Path(run["llvm_src"]) / "include/llvm/IR/FixedMetadataKinds.def"
    if not path.is_file():
        return {}
    return {num: name for name, num in re.findall(
        r'LLVM_FIXED_MD_KIND\(\w+,\s*"([^"]+)",\s*(\d+)\)',
        path.read_text(errors="replace"))}


def unsupported_feature(line, md_names):
    """Parse an "ERROR: Unsupported ..." line into (category, feature)."""
    what, _, detail = line[len("ERROR: Unsupported "):].strip().partition(":")
    detail = detail.strip()
    if what == "instruction":
        name = describe_instruction(detail)
        return ("Intrinsics" if name.startswith("llvm.") else "Instructions",
                name)
    if what == "attribute":
        # Leave out types, as in sret(%struct.S), but not the interesting
        # part of, say, captures(address).
        return "Attributes", re.sub(
            r"^(sret|byval|byref|inalloca|preallocated)\(.*", r"\1", detail)
    if what == "metadata":
        # Kinds that aren't built into LLVM are numbered as they are used, so
        # their numbers don't mean anything outside of the test.
        return "Metadata", md_names.get(detail, "custom metadata" if md_names
                                        else f"kind {detail}")
    if what == "type":
        m = re.match(r'target\("([^"]+)"', detail)
        return "Types", f'target("{m.group(1)}")' if m else detail
    if what == "interprocedural transformation":
        # Leave out the name of the global variable.
        return "Other", what + ": " + re.sub(r"[@%'\"]\S+", "...", detail)
    if what == "constant":
        return "Other", what
    return "Other", f"{what}: {detail}" if detail else what


def alive2_unsupported(run, results_dir):
    """Tally what Alive2 reported as unsupported or approximated.

    Returns [(category, number of reports, [(feature, number of reports)])],
    or None if the results don't include all of Alive2's reports."""
    if not run.get("all_alive2_reports"):
        return None
    md_names = metadata_names(run)
    by_category = collections.Counter()
    by_feature = collections.defaultdict(collections.Counter)
    for path in (results_dir / "alive2-reports").glob("*.txt"):
        found = set()
        in_approx = False
        with open(path, errors="replace") as f:
            for line in f:
                if line.startswith("ERROR: Unsupported "):
                    found.add(unsupported_feature(line, md_names))
                if in_approx and line.startswith(" - "):
                    name = line[3:].strip()
                    m = re.match(r"Unknown libcall: @?(.*)", name)
                    if m:
                        name = (intrinsic_name(m.group(1))
                                if m.group(1).startswith("llvm.")
                                else "library function " + m.group(1))
                    found.add((APPROXIMATED, name))
                else:
                    in_approx = line.startswith("Approximations done:")
        by_category.update({c for c, _ in found})
        for c, feature in found:
            by_feature[c][feature] += 1
    # Approximations go last, since they aren't outright rejected.
    return [(c, n, sorted(by_feature[c].items(), key=lambda x: (-x[1], x[0])))
            for c, n in sorted(by_category.items(), key=lambda x:
                               (x[0] == APPROXIMATED, x[0] == "Other",
                                -x[1], x[0]))]


def test_group(rel_path):
    """The directory a test is counted under: Transforms/<Pass>."""
    parts = rel_path.split("/")
    return "/".join(parts[:2]) if len(parts) > 2 else "/".join(parts[:-1])


# --- Building the report ----------------------------------------------------

class Report:
    def __init__(self, run, results, results_dir):
        self.run = run
        self.tests = [t for t in results["tests"]
                      if t["code"] not in NOT_RUN_CODES]
        self.counts = collections.Counter(t["code"] for t in self.tests)
        self.total = sum(self.counts.values())
        descr = dict(RESULT_CODES)
        self.codes = [
            (c, descr.get(c, c), self.counts.get(c, 0))
            for c in [c for c, _ in RESULT_CODES] + sorted(
                c for c in self.counts if c not in descr)
            if self.counts.get(c, 0) or c in ALWAYS_SHOWN]

        self.failures = sorted(
            (analyze(t, run, results_dir) for t in self.tests
             if t["code"] in PROBLEM_CODES),
            key=failure_order)
        self.kind_counts = collections.Counter(f.kind for f in self.failures)
        self.error_counts = collections.Counter(
            f.error for f in self.failures if f.kind == KIND_UNSOUND)

        # [(reason, [test name])], most common reason first.
        unsupported = collections.defaultdict(list)
        for t in self.tests:
            if t["code"] == "UNSUPPORTED":
                unsupported[unsupported_reason(t, run)].append(
                    split_test_name(t["name"]))
        self.unsupported = sorted(
            ((reason, sorted(names)) for reason, names in unsupported.items()),
            key=lambda u: (-len(u[1]), u[0]))

        self.alive2_unsupported = alive2_unsupported(run, results_dir)

        groups = collections.defaultdict(collections.Counter)
        for t in self.tests:
            groups[test_group(split_test_name(t["name"]))][t["code"]] += 1
        self.groups = sorted(groups.items())
        self.group_codes = [c for c, _, n in self.codes if n]

    def directories(self):
        return self.run.get("tests", [])

    def config_rows(self):
        run = self.run
        started = datetime.datetime.fromisoformat(run["started"])
        host = run.get("host", {})
        rows = [
            ("Date", started.strftime("%Y-%m-%d %H:%M %Z").strip()),
            ("Wall time", format_duration(run["elapsed_seconds"])),
            ("Tests run", ", ".join(self.directories())),
            ("Alive2 commit", format_commit(run.get("alive2_commit"))),
            ("LLVM commit", format_commit(run.get("llvm_commit"))),
            ("LLVM assertions", run.get("llvm_assertions") or "unknown"),
            ("Alive2 flags", " ".join(run.get("tv_args", [])) or "none"),
            ("Memory limit", f"{run['mem_limit_gb']:g} GB per opt process"
                             if run.get("mem_limit_gb") else "none"),
            ("Host", f"{host.get('system', '?')} {host.get('machine', '?')}, "
                     f"{host.get('cpus', '?')} CPUs"),
        ]
        if run.get("llvm_src"):
            rows.insert(3, ("LLVM source", run["llvm_src"]))
        return rows

    def share(self, n):
        return f"{100 * n / self.total:.1f}%" if self.total else "-"


# --- Markdown ----------------------------------------------------------------

def md_escape(text):
    return str(text).replace("|", "\\|")


def md_code(text):
    return f"`{text}`" if "`" not in text else f"`` {text} ``"


def fence(text, lang=""):
    ticks = "```"
    while ticks in text:
        ticks += "`"
    return [f"{ticks}{lang}", text, ticks, ""]


def make_markdown(r):
    L = [f"# {TITLE}", ""]
    dirs = ", ".join(md_code(d) for d in r.directories())
    L += [f"Tests run: {dirs} ({r.total} tests)", ""]

    L += ["## Results", "",
          "| Result | Description | Tests | Share |", "|---|---|--:|--:|"]
    for code, descr, n in r.codes:
        L.append(f"| {code} | {md_escape(descr)} | {n} | {r.share(n)} |")
    L += [f"| **Total** | | **{r.total}** | |", "", PASS_NOTE, ""]

    if r.failures:
        L += ["## Failures by kind", "", "| Kind | Tests |", "|---|--:|"]
        for k in KINDS:
            if r.kind_counts[k]:
                L.append(f"| {k} | {r.kind_counts[k]} |")
        L.append("")
        if r.error_counts:
            L += ["| Alive2 error | Tests |", "|---|--:|"]
            for e, n in r.error_counts.most_common():
                L.append(f"| {md_escape(e or '?')} | {n} |")
            L.append("")

    if r.unsupported:
        L += ["## Unsupported by opt", "",
              "lit skipped these tests because something they need is missing.", "",
              "| Reason | Count | Tests |", "|---|--:|---|"]
        for reason, names in r.unsupported:
            L.append(f"| {md_escape(reason)} | {len(names)} | "
                     + "<br>".join(md_code(n) for n in names) + " |")
        L.append("")

    if r.alive2_unsupported:
        def rows(features):
            return (["| Feature | Reports |", "|---|--:|"]
                    + [f"| {md_escape(md_code(f))} | {n} |"
                       for f, n in features] + [""])
        L += ["## Unsupported by Alive2", "", ALIVE2_UNSUPPORTED_NOTE, ""]
        for category, n, features in r.alive2_unsupported:
            L += [f"### {category} ({count_reports(n)})", ""]
            if category == APPROXIMATED:
                L += [APPROXIMATED_NOTE, ""]
            L += rows(features[:UNSUPPORTED_ROWS])
            rest = features[UNSUPPORTED_ROWS:]
            if rest:
                L += [f"<details><summary>{len(rest)} more</summary>", ""]
                L += rows(rest) + ["</details>", ""]

    if len(r.groups) > 1:
        L += ["## Results by directory", "",
              "| Directory | " + " | ".join(r.group_codes) + " |",
              "|---|" + "--:|" * len(r.group_codes)]
        for g, c in r.groups:
            L.append(f"| {md_code(g)} | " +
                     " | ".join(str(c.get(k, 0)) for k in r.group_codes)
                     + " |")
        L.append("")

    if r.failures:
        L += ["## Failures", "", REPRO_NOTE, ""]
        for f in r.failures:
            L += [f"### {f.name}", "", f"**{f.kind}**"
                  + (f": {f.error}" if f.error else "")
                  + f" (lit result: {f.code})", ""]
            meta = []
            if f.function:
                meta.append(f"function {md_code('@' + f.function)}")
            if f.pass_name:
                meta.append(f"pass {md_code(f.pass_name)}")
            if f.report_name:
                meta.append(f"report {md_code(f.report_name)}")
            if meta:
                L += [", ".join(meta), ""]
            if f.repro:
                L += ["To reproduce:", ""] + fence(f.repro, "sh")
            if f.kind == KIND_UNSOUND:
                if f.test_ir:
                    L += ["In the test file:", ""] + fence(f.test_ir, "llvm")
                L += ["Source:", ""] + fence(f.src_ir, "llvm")
                if f.tgt_ir:
                    L += ["Target:", ""] + fence(f.tgt_ir, "llvm")
                L += ["Alive2's verdict:", ""] + fence(f.verdict)
            elif f.crash:
                L += fence(f.crash)
                if f.test_ir:
                    L += ["In the test file:", ""] + fence(f.test_ir, "llvm")
            else:
                L += ["lit output:", ""] + fence(f.output.strip())

    L += ["## Configuration", "", "| | |", "|---|---|"]
    for k, v in r.config_rows():
        L.append(f"| {k} | {md_escape(v)} |")
    return "\n".join(L) + "\n"


# --- HTML --------------------------------------------------------------------

CSS = """
body { font-family: system-ui, sans-serif; max-width: 70rem;
       margin: 2rem auto; padding: 0 1rem; line-height: 1.5;
       color: #1a1a1a; }
h1 { margin-bottom: 0.2rem; }
.subtitle { color: #555; margin-top: 0; }
table { border-collapse: collapse; margin: 1rem 0; }
th, td { border: 1px solid #ccc; padding: 0.25rem 0.7rem; text-align: left;
         vertical-align: top; }
th { background: #f3f3f3; }
td.n { text-align: right; font-variant-numeric: tabular-nums; }
td.zero { color: #bbb; }
code { font-size: 0.9em; }
pre { font-size: 0.85rem; line-height: 1.35; background: #f8f8f8;
      border: 1px solid #e3e3e3; border-radius: 4px; padding: 0.6rem 0.8rem;
      overflow-x: auto; max-height: 40rem; }
pre.command { white-space: pre-wrap; overflow-wrap: anywhere; }
.failure { border-top: 2px solid #ddd; margin-top: 2.5rem; }
.failure h3 { font-family: ui-monospace, monospace; font-size: 1.05rem;
              word-break: break-all; }
.kind { font-weight: 600; }
.kind-unsound { color: #b00020; }
.kind-crash { color: #8a4b00; }
.meta { color: #444; }
.label { font-weight: 600; margin: 1rem 0 0.2rem; }
.error-line { color: #b00020; font-weight: 600; }
details summary { cursor: pointer; color: #333; margin: 0.5rem 0; }
a { color: #0645ad; }
a.headerlink { color: #c60f0f; margin-left: 6px; padding: 0 4px;
               text-decoration: none; opacity: 0; }
:is(h2, h3):hover > a.headerlink, a.headerlink:focus { opacity: 1; }
a.headerlink:hover { background: #ccc; color: white; }
@media (hover: none) { a.headerlink { opacity: 1; } }
"""


def esc(s):
    return html.escape(str(s))


def heading(level, text, anchor=None):
    """A heading followed by a link to itself that shows up when the mouse is
    over the heading, like the ones in LLVM's documentation. The heading's id
    is made from its text unless one is given."""
    anchor = anchor or slug(text).lower()
    return (f'<h{level} id="{anchor}">{esc(text)}<a class="headerlink" '
            f'href="#{anchor}" title="Link to this heading" '
            f'aria-label="Link to this heading">&para;</a></h{level}>')


class AliveIRLexer(LlvmLexer):
    """LLVM IR, plus the ways that Alive2's printing of it differs."""
    name = "Alive2 IR"
    aliases = []
    filenames = []
    mimetypes = []

    tokens = {
        "root": [
            (r"^#\d+:", Name.Label),              # unnamed block
            (r"%#\d+", Name.Variable.Anonymous),  # unnamed value
            (r"(gep|memcpy|memmove|memset|memcmp|bcmp|strlen|malloc|calloc"
             r"|bswap|bitreverse|ctpop|ctlz|cttz|abs|[su](max|min)"
             r"|fabs|fma|fmuladd|fmax|fmin|fmaximum|fminimum|copysign|sqrt"
             r"|nowrite)(?![\w.:-])", Keyword),
            inherit,
        ],
    }

    def get_tokens_unprocessed(self, text, stack=("root",)):
        # Show anything else the lexer doesn't know as plain text; by default
        # Pygments draws a red box around it.
        for pos, tok, val in super().get_tokens_unprocessed(text, stack):
            yield pos, Text if tok is Error else tok, val


def ir_html(text):
    code = highlight(text, AliveIRLexer(), HtmlFormatter(nowrap=True))
    return f'<pre class="highlight">{code}</pre>'


def verdict_html(text):
    out = []
    for line in text.splitlines():
        if line.startswith(("ERROR:", "Transformation doesn't verify!")):
            out.append(f'<span class="error-line">{esc(line)}</span>')
        else:
            out.append(esc(line))
    return "<pre>" + "\n".join(out) + "</pre>"


def num_cell(n):
    cls = "n zero" if n == 0 else "n"
    return f'<td class="{cls}">{n}</td>'


def kind_class(kind):
    return {KIND_UNSOUND: "kind-unsound",
            KIND_CRASH: "kind-crash"}.get(kind, "")


def make_html(r):
    H = []
    dirs = ", ".join(f"<code>{esc(d)}</code>" for d in r.directories())
    run = r.run
    H += [f"<h1>{esc(TITLE)}</h1>",
          f'<p class="subtitle">Tests run: {dirs} &middot; {r.total} tests '
          f"&middot; LLVM {esc(format_commit(run.get('llvm_commit')))} "
          f"&middot; Alive2 {esc(format_commit(run.get('alive2_commit')))}"
          "</p>"]

    H += [heading(2, "Results"), "<table>",
          "<tr><th>Result</th><th>Description</th><th>Tests</th>"
          "<th>Share</th></tr>"]
    for code, descr, n in r.codes:
        H.append(f"<tr><td>{esc(code)}</td><td>{esc(descr)}</td>"
                 f"{num_cell(n)}<td class=\"n\">{r.share(n)}</td></tr>")
    H += [f"<tr><th>Total</th><th></th><td class=\"n\"><b>{r.total}</b>"
          "</td><td></td></tr>", "</table>", f"<p>{esc(PASS_NOTE)}</p>"]

    if r.failures:
        H += [heading(2, "Failures by kind"), "<table>",
              "<tr><th>Kind</th><th>Tests</th></tr>"]
        for k in KINDS:
            if r.kind_counts[k]:
                H.append(f"<tr><td>{esc(k)}</td>"
                         f"{num_cell(r.kind_counts[k])}</tr>")
        H.append("</table>")
        if r.error_counts:
            H += ["<table>", "<tr><th>Alive2 error</th><th>Tests</th></tr>"]
            for e, n in r.error_counts.most_common():
                H.append(f"<tr><td>{esc(e or '?')}</td>{num_cell(n)}</tr>")
            H.append("</table>")

    if r.unsupported:
        H += [heading(2, "Unsupported by opt"),
              "<p>lit skipped these tests because something they need is missing.</p>",
              "<table>",
              "<tr><th>Reason</th><th>Count</th><th>Tests</th></tr>"]
        for reason, names in r.unsupported:
            H.append(f"<tr><td>{esc(reason)}</td>{num_cell(len(names))}<td>"
                     + "<br>".join(f"<code>{esc(n)}</code>" for n in names)
                     + "</td></tr>")
        H.append("</table>")

    if r.alive2_unsupported:
        def table(features):
            return ["<table>", "<tr><th>Feature</th><th>Reports</th></tr>",
                    *(f"<tr><td><code>{esc(f)}</code></td>{num_cell(n)}</tr>"
                      for f, n in features), "</table>"]
        H += [heading(2, "Unsupported by Alive2"),
              f"<p>{esc(ALIVE2_UNSUPPORTED_NOTE)}</p>"]
        for category, n, features in r.alive2_unsupported:
            H.append(heading(3, f"{category} ({count_reports(n)})",
                             "unsupported-by-alive2-"
                             + slug(category).lower()))
            if category == APPROXIMATED:
                H.append(f"<p>{esc(APPROXIMATED_NOTE)}</p>")
            H += table(features[:UNSUPPORTED_ROWS])
            rest = features[UNSUPPORTED_ROWS:]
            if rest:
                H += [f"<details><summary>{len(rest)} more</summary>",
                      *table(rest), "</details>"]

    if len(r.groups) > 1:
        H += [heading(2, "Results by directory"), "<table>",
              "<tr><th>Directory</th>"
              + "".join(f"<th>{esc(c)}</th>" for c in r.group_codes)
              + "</tr>"]
        for g, c in r.groups:
            H.append(f"<tr><td><code>{esc(g)}</code></td>"
                     + "".join(num_cell(c.get(k, 0)) for k in r.group_codes)
                     + "</tr>")
        H.append("</table>")

    if r.failures:
        H += [heading(2, "Failures"), f"<p>{esc(REPRO_NOTE)}</p>", "<table>",
              "<tr><th>Test</th><th>Kind</th><th>Details</th></tr>"]
        for f in r.failures:
            H.append(f'<tr><td><a href="#{f.anchor}"><code>{esc(f.name)}'
                     f"</code></a></td><td>{esc(f.kind)}</td>"
                     f"<td>{esc(f.error)}</td></tr>")
        H.append("</table>")

        for f in r.failures:
            H += ['<section class="failure">',
                  heading(3, f.name, f.anchor),
                  f'<p><span class="kind {kind_class(f.kind)}">'
                  f"{esc(f.kind)}</span>"
                  + (f": {esc(f.error)}" if f.error else "")
                  + f" <span class=\"meta\">(lit result: {esc(f.code)})"
                  "</span></p>"]
            meta = []
            if f.function:
                meta.append(f"function <code>@{esc(f.function)}</code>")
            if f.pass_name:
                meta.append(f"pass <code>{esc(f.pass_name)}</code>")
            if f.report_name:
                meta.append(f"report <code>{esc(f.report_name)}</code>")
            if meta:
                H.append(f'<p class="meta">{", ".join(meta)}</p>')
            if f.repro:
                H += ['<p class="label">To reproduce</p>',
                      f'<pre class="command">{esc(f.repro)}</pre>']

            if f.kind == KIND_UNSOUND:
                H += ['<p class="label">Alive2\'s verdict</p>',
                      verdict_html(f.verdict),
                      '<p class="label">Source</p>', ir_html(f.src_ir)]
                if f.tgt_ir:
                    H += ['<p class="label">Target</p>', ir_html(f.tgt_ir)]
                if f.test_ir:
                    H += ["<details><summary>The function in the test file"
                          "</summary>", ir_html(f.test_ir), "</details>"]
            elif f.crash:
                H.append(f"<pre>{esc(f.crash)}</pre>")
                if f.test_ir:
                    H += ['<p class="label">The function in the test file'
                          '</p>', ir_html(f.test_ir)]
            H += ["<details><summary>lit output</summary>",
                  f"<pre>{esc(f.output.strip())}</pre>", "</details>",
                  "</section>"]

    H += [heading(2, "Configuration"), "<table>"]
    for k, v in r.config_rows():
        H.append(f"<tr><th>{esc(k)}</th><td>{esc(v)}</td></tr>")
    H.append("</table>")

    style = CSS + HtmlFormatter(style="default").get_style_defs(".highlight")
    return ("<!DOCTYPE html>\n<html lang=\"en\">\n<head>\n"
            "<meta charset=\"utf-8\">\n"
            "<meta name=\"viewport\" content=\"width=device-width, "
            "initial-scale=1\">\n"
            f"<title>{esc(TITLE)}</title>\n<style>{style}</style>\n"
            "</head>\n<body>\n" + "\n".join(H) + "\n</body>\n</html>\n")


def main():
    p = argparse.ArgumentParser(
        description=__doc__.split("\n\n")[0],
        formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument("results", type=Path,
                   help="directory written by transforms-run.py")
    p.add_argument("-o", "--output", type=Path,
                   help="directory to write the report into (default: the "
                        "results directory)")
    args = p.parse_args()
    out = args.output or args.results

    run = load_json(args.results / "run.json")
    results = load_json(args.results / "results.json")
    report = Report(run, results, args.results)
    if report.alive2_unsupported is None:
        print("note: these results have only some of Alive2's reports, so the "
              "report won't say what Alive2 doesn't support", file=sys.stderr)

    out.mkdir(parents=True, exist_ok=True)
    (out / "report.md").write_text(make_markdown(report))
    (out / "index.html").write_text(make_html(report))

    print(f"report written to {out / 'index.html'}")


if __name__ == "__main__":
    main()
