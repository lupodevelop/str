#!/usr/bin/env python3
"""
Mutation testing: changes one operator at a time in the sources and checks that
the test suite fails. Works on temporary copies of the project.

Usage:
    python3 scripts/mutate.py [--since REF] [--jobs N] [FILE ...]

With --since, only the lines changed after REF are mutated. Exits with status 1
when a mutant survives.
"""
import argparse
import os
import queue
import re
import shutil
import subprocess
import sys
import tempfile
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
TIMEOUT_SECONDS = 60

SWAPS = {
    "<=": "<",
    ">=": ">",
    "<": "<=",
    ">": ">=",
    "==": "!=",
    "!=": "==",
    "&&": "||",
    "||": "&&",
    "+": "-",
    "-": "+",
    "True": "False",
    "False": "True",
}
OPERATOR_RE = re.compile(r"(?<= )(<=|>=|==|!=|&&|\|\||<|>|\+|-)(?= )|\b(True|False)\b(?! ->)")
STRING_RE = re.compile(r'"(?:\\.|[^"\\])*"')


def changed_lines(ref, file):
    diff = subprocess.run(
        ["git", "diff", "-U0", ref, "--", str(file)],
        cwd=ROOT, check=True, capture_output=True, text=True,
    ).stdout
    lines = set()
    for start, count in re.findall(r"^@@ .* \+(\d+)(?:,(\d+))? @@", diff, re.MULTILINE):
        lines.update(range(int(start), int(start) + int(count or 1)))
    return lines


def mutants(file, only_lines):
    lines = (ROOT / file).read_text(encoding="utf-8").splitlines(keepends=True)
    for number, line in enumerate(lines, 1):
        if only_lines is not None and number not in only_lines:
            continue
        code = STRING_RE.sub(lambda m: "." * len(m[0]), line).split("//")[0]
        for match in OPERATOR_RE.finditer(code):
            changed = line[:match.start()] + SWAPS[match[0]] + line[match.end():]
            source = "".join(lines[:number - 1] + [changed] + lines[number:])
            yield file, number, changed.strip(), source


def outcome(project):
    def gleam(command):
        return subprocess.run(
            ["gleam", command], cwd=project, timeout=TIMEOUT_SECONDS,
            stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL,
        ).returncode

    try:
        if gleam("build") != 0:
            return "invalid"
        return "survived" if gleam("test") == 0 else "killed"
    except subprocess.TimeoutExpired:
        return "killed"


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--since")
    parser.add_argument("--jobs", type=int, default=max(1, (os.cpu_count() or 2) // 2))
    parser.add_argument("files", nargs="*", type=Path)
    args = parser.parse_args()

    files = args.files or sorted(p.relative_to(ROOT) for p in ROOT.glob("src/**/*.gleam"))
    pending = [
        mutant
        for file in files
        for mutant in mutants(file, changed_lines(args.since, file) if args.since else None)
    ]

    with tempfile.TemporaryDirectory() as directory:
        projects = queue.Queue()
        for index in range(args.jobs):
            project = Path(directory) / str(index)
            shutil.copytree(ROOT, project, ignore=shutil.ignore_patterns(".git"))
            projects.put(project)
        if outcome(projects.queue[0]) != "survived":
            sys.exit("The test suite must pass before mutating the sources")

        def run(mutant):
            file, number, line, source = mutant
            project = projects.get()
            target = project / file
            original = target.read_text(encoding="utf-8")
            target.write_text(source, encoding="utf-8")
            result = outcome(project)
            target.write_text(original, encoding="utf-8")
            projects.put(project)
            if result == "survived":
                print(f"survived {file}:{number}: {line}", flush=True)
            return result

        with ThreadPoolExecutor(args.jobs) as pool:
            results = list(pool.map(run, pending))

    print(", ".join(f"{results.count(r)} {r}" for r in ("killed", "survived", "invalid")))
    sys.exit(1 if "survived" in results else 0)


if __name__ == "__main__":
    main()
