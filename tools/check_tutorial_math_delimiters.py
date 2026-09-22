#!/usr/bin/env python3
"""Fail fast on math delimiters that this Quarto site renders literally."""

from pathlib import Path
import re
import sys

root = Path(__file__).resolve().parents[1] / "tutorial"
problems = []
for path in sorted(root.rglob("*")):
    if path.suffix not in {".qmd", ".md"} or "_site" in path.parts:
        continue
    fenced = False
    for number, line in enumerate(path.read_text().splitlines(), 1):
        if line.lstrip().startswith("```"):
            fenced = not fenced
            continue
        if fenced:
            continue
        if r"\(" in line or r"\)" in line or r"\[" in line or r"\]" in line:
            problems.append(f"{path.relative_to(root.parent)}:{number}: use $...$ or $$...$$, not backslash delimiters")
        # A dollar that is not escaped must occur in pairs on a prose line.
        dollars = len(re.findall(r"(?<!\\)\$", line))
        if dollars % 2:
            problems.append(f"{path.relative_to(root.parent)}:{number}: unmatched dollar delimiter")

if problems:
    print("TUTORIAL_MATH_DELIMITER_FAIL", *problems, sep="\n", file=sys.stderr)
    sys.exit(1)
print("TUTORIAL_MATH_DELIMITER_PASS")
