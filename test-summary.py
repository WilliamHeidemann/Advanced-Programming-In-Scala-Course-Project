#!/usr/bin/env python3
"""Run Scala CLI tests and summarize ScalaCheck results.

Usage: ./test-summary.py 14-lens
       ./test-summary.py 14-lens --test-only '*LensesSpec'

Relative folder paths are resolved from this script's directory.
Additional arguments are passed to scala-cli test.
"""

import os
import re
import subprocess
import sys
from pathlib import Path


ROOT = Path(__file__).resolve().parent
RESULT = re.compile(r"^([+!]) (.+)$")
SEED = re.compile(r"^failing seed for (.+) is (\S+)\s*$")
SUMMARY = re.compile(r"^(?:Passed|Failed): Total \d+, Failed \d+, Errors \d+, Passed \d+\s*$")
PROGRESS = re.compile(r"^(?:Compiling|Compiled) project(?: .*)?$")
EXERCISE = re.compile(r"\bEx(\d+)(?:\.(\d+))?", re.IGNORECASE)
ANSI_ESCAPE = re.compile(r"\x1b\[[0-?]*[ -/]*[@-~]")


def sort_key(result):
    match = EXERCISE.search(result["text"])
    if match:
        return (0, int(match.group(1)), int(match.group(2) or 0), result["text"])
    return (1, 0, 0, result["text"])


def summarize(output):
    results = []
    diagnostics = []
    summary = None
    current = None

    for line in ANSI_ESCAPE.sub("", output).splitlines():
        result = RESULT.match(line)
        if SEED.match(line):
            current = None
        elif result:
            current = {"passed": result.group(1) == "+", "text": result.group(2), "details": []}
            results.append(current)
        elif SUMMARY.match(line):
            summary = line.strip()
            current = None
        elif PROGRESS.match(line):
            current = None
        elif line == "Error: ScalaCheck tests failed." and results:
            current = None
        elif current is not None and not current["passed"]:
            if not line.lstrip().startswith("> ARG_0:"):
                current["details"].append(line.rstrip())
        else:
            diagnostics.append(line)

    return sorted(results, key=sort_key), summary, diagnostics


def main(args):
    if not args or args[0] in ("-h", "--help"):
        print(__doc__.strip())
        return 0 if args else 2

    folder = Path(args[0]).expanduser()
    if not folder.is_absolute():
        folder = ROOT / folder
    if not folder.is_dir():
        print(f"Not a directory: {folder}", file=sys.stderr)
        return 2

    command = ["scala-cli", "test", ".", "--color", "never", *args[1:]]
    print(f"Running tests in {folder.resolve()}...", flush=True)
    try:
        run = subprocess.run(
            command, cwd=folder, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
            text=True, errors="replace", check=False,
        )
    except FileNotFoundError:
        print("Could not find scala-cli on PATH.", file=sys.stderr)
        return 127
    except KeyboardInterrupt:
        print("\nInterrupted.", file=sys.stderr)
        return 130

    results, summary, diagnostics = summarize(run.stdout)
    if not results:
        if run.stdout:
            print(run.stdout, end="" if run.stdout.endswith("\n") else "\n")
        else:
            print("No test results or output were produced.")
        return run.returncode

    if summary:
        print(f"\n{summary}")
    else:
        passed = sum(result["passed"] for result in results)
        print(f"\nResults: {len(results)} total, {passed} passed, {len(results) - passed} unsuccessful")

    use_color = sys.stdout.isatty() and not os.environ.get("NO_COLOR")
    for passed_status, title in ((False, "FAILED / ERRORS"), (True, "PASSED")):
        group = [result for result in results if result["passed"] == passed_status]
        if not group:
            continue
        color = "\033[32m" if passed_status else "\033[31m"
        prefix, reset = (color, "\033[0m") if use_color else ("", "")
        print(f"\n{prefix}{title} ({len(group)}){reset}")
        for result in group:
            print(f"{prefix}  {'+' if passed_status else '!'} {result['text']}{reset}")
            for detail in result["details"]:
                print(f"{prefix}    {detail}{reset}")

    if any(line.strip() for line in diagnostics):
        print("\nOther output:")
        print("\n".join(diagnostics).strip())

    return run.returncode


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
