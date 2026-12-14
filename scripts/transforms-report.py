#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.9"
# dependencies = ["markdown"]
# ///
"""Turn the results of transforms-run.py into a Markdown and HTML report.

Reads results.json and run.json from the results directory and writes:

  report.md     a Markdown summary of the results
  index.html    the same summary, rendered to HTML

The report goes into the results directory unless -o names another one.

  scripts/transforms-report.py out/

Markdown is rendered with pandoc if it is on PATH, otherwise with the Python
"markdown" package.
"""

import argparse
import collections
import datetime
import html
import json
import shutil
import subprocess
import sys
from pathlib import Path

TITLE = "Alive2 on LLVM's Transforms tests"

# lit result codes in display order, with descriptions.  Codes lit reports
# that are not listed here are still shown, after these.
RESULT_CODES = [
    ("PASS", "Passed (Alive2 found no problems)"),
    ("FAIL", "Failed"),
    ("TIMEOUT", "Timed out"),
    ("UNRESOLVED", "Unresolved"),
    ("XFAIL", "Expectedly failed"),
    ("XPASS", "Unexpectedly passed"),
    ("UNSUPPORTED", "Unsupported"),
    ("FLAKYPASS", "Passed with retry"),
    ("FIXED", "Passed after update"),
]

# Shown even when zero, so a clean run says so explicitly.
ALWAYS_SHOWN = {"PASS", "FAIL", "TIMEOUT"}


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


def format_duration(seconds):
    seconds = int(round(seconds))
    h, rem = divmod(seconds, 3600)
    m, s = divmod(rem, 60)
    return f"{h}h {m:02d}m {s:02d}s" if h else f"{m}m {s:02d}s"


def format_commit(commit):
    if not commit:
        return "unknown"
    return f"{commit['hash'][:12]} ({commit['date']})"


def md_escape(text):
    return str(text).replace("|", "\\|")


def make_markdown(run, results):
    counts = collections.Counter(t["code"] for t in results["tests"])
    total = sum(counts.values())

    descr = dict(RESULT_CODES)
    order = [c for c, _ in RESULT_CODES] + sorted(
        c for c in counts if c not in descr)

    lines = [
        f"# {TITLE}",
        "",
        "## Results",
        "",
        "| Result | Description | Tests | Share |",
        "|---|---|--:|--:|",
    ]
    for code in order:
        n = counts.get(code, 0)
        if n == 0 and code not in ALWAYS_SHOWN:
            continue
        share = f"{100 * n / total:.1f}%" if total else "-"
        lines.append(f"| {code} | {md_escape(descr.get(code, code))} "
                     f"| {n} | {share} |")
    lines.append(f"| **Total** | | **{total}** | |")

    def row(name, value):
        return f"| {name} | {md_escape(value)} |"

    started = datetime.datetime.fromisoformat(run["started"])
    host = run.get("host", {})
    lines += [
        "",
        "## Configuration",
        "",
        "| | |",
        "|---|---|",
        row("Date", started.strftime("%Y-%m-%d %H:%M %Z").strip()),
        row("Wall time", format_duration(run["elapsed_seconds"])),
        row("Alive2 commit", format_commit(run.get("alive2_commit"))),
        row("LLVM commit", format_commit(run.get("llvm_commit"))),
        row("LLVM assertions", run.get("llvm_assertions") or "unknown"),
        row("Alive2 flags",
            " ".join(f"`{a}`" for a in run.get("tv_args", [])) or "none"),
        row("Tests", ", ".join(f"`{t}`" for t in run.get("tests", []))),
        row("Host", f"{host.get('system', '?')} {host.get('machine', '?')}, "
                    f"{host.get('cpus', '?')} CPUs"),
    ]
    return "\n".join(lines) + "\n"


HTML_TEMPLATE = """<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>{title}</title>
<style>
  body {{ font-family: system-ui, sans-serif; max-width: 52rem;
         margin: 2rem auto; padding: 0 1rem; line-height: 1.5;
         color: #1a1a1a; }}
  table {{ border-collapse: collapse; margin: 1rem 0; }}
  th, td {{ border: 1px solid #ccc; padding: 0.3rem 0.7rem; }}
  th {{ background: #f3f3f3; }}
  td:nth-child(n+3) {{ font-variant-numeric: tabular-nums; }}
  code {{ font-size: 0.9em; }}
</style>
</head>
<body>
{body}
</body>
</html>
"""


def render_html(markdown_text):
    """Render Markdown to an HTML fragment using pandoc or python-markdown."""
    pandoc = shutil.which("pandoc")
    if pandoc:
        return subprocess.run(
            [pandoc, "--from=gfm", "--to=html"], input=markdown_text,
            capture_output=True, text=True, check=True).stdout
    try:
        import markdown
    except ImportError:
        die("need pandoc on PATH or the Python 'markdown' package "
            "to render HTML")
    return markdown.markdown(markdown_text, extensions=["tables"])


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

    md = make_markdown(run, results)
    out.mkdir(parents=True, exist_ok=True)
    (out / "report.md").write_text(md)
    (out / "index.html").write_text(
        HTML_TEMPLATE.format(title=html.escape(TITLE), body=render_html(md)))

    print(f"report written to {out / 'index.html'}")


if __name__ == "__main__":
    main()
