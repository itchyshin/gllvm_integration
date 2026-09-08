#!/usr/bin/env python3
"""Fail if reader-facing tutorial notation drifts from the manuscript."""

from html import unescape
from pathlib import Path
import re
import sys


ROOT = Path(__file__).resolve().parents[1]
MS = ROOT / "MS/revision-2026-09-07/main.tex"
FRAMEWORK = ROOT / "tutorial/framework.qmd"
CORE = (
    ROOT / "tutorial/framework.qmd",
    ROOT / "tutorial/dogs.qmd",
    ROOT / "tutorial/red-knots.qmd",
    ROOT / "tutorial/charr.qmd",
    ROOT / "tutorial/random-slopes.qmd",
    ROOT / "analysis/SPEC.md",
    ROOT / "analysis/extensions/SYMBOLIC-MODEL.md",
)
RENDERED_CORE = tuple(
    ROOT / "tutorial" / "_site" / f"{name}.html"
    for name in ("framework", "dogs", "red-knots", "charr", "random-slopes")
)


def prose(path: Path) -> str:
    """Return reader-facing source, omitting executable fenced-code blocks."""
    inside = False
    lines = []
    for line in path.read_text().splitlines():
        if line.startswith(chr(96) * 3):
            inside = not inside
            continue
        if not inside:
            lines.append(line)
    if inside:
        raise AssertionError(f"{path}: unclosed fenced code block")
    return "\n".join(lines)


def require(path: Path, items: tuple[str, ...]) -> list[str]:
    body = prose(path)
    return [f"{path.relative_to(ROOT)}: missing {item}" for item in items if item not in body]


def reject(path: Path, patterns: tuple[str, ...]) -> list[str]:
    body = prose(path)
    issues = []
    for pattern in patterns:
        if re.search(pattern, body):
            issues.append(f"{path.relative_to(ROOT)}: obsolete notation matching /{pattern}/")
    return issues


def rendered_math_and_prose(path: Path) -> str:
    """Remove displayed code so rendered teaching notation can be inspected."""
    body = unescape(path.read_text(errors="replace"))
    return re.sub(r"<(?:pre|code)\b[^>]*>.*?</(?:pre|code)>", "", body,
                  flags=re.IGNORECASE | re.DOTALL)


def reject_rendered(path: Path, patterns: tuple[str, ...]) -> list[str]:
    body = rendered_math_and_prose(path)
    issues = []
    for pattern in patterns:
        if re.search(pattern, body):
            issues.append(
                f"{path.relative_to(ROOT)}: rendered legacy notation matching /{pattern}/"
            )
    return issues


def main() -> int:
    issues: list[str] = []
    manuscript = MS.read_text()
    canonical = (
        r"y_{ijt}",
        r"\mu_t",
        r"\beta_{tp}",
        r"x_{ijp}",
        r"u_{it}",
        r"e_{ijt}",
        r"\mathbf{u}_i",
        r"\mathbf{e}_{ij}",
        r"\boldsymbol{\Sigma}_B",
        r"\boldsymbol{\Sigma}_W",
        r"\boldsymbol{\Psi}_B",
        r"\boldsymbol{\Psi}_W",
    )
    issues.extend(
        f"{MS.relative_to(ROOT)}: expected canonical symbol absent: {item}"
        for item in canonical if item not in manuscript
    )
    issues.extend(require(FRAMEWORK, canonical))

    # These were the pre-revision competing symbols. R object names inside
    # fenced code are deliberately excluded: they are API/code identifiers.
    obsolete = (
        r"\\boldsymbol\\Sigma(?![_^{])",
        r"\\boldsymbol\\Lambda(?![_^{])",
        r"\\boldsymbol\\Psi(?![_^{])",
        r"(?<!boldsymbol\{)\\Sigma_[BW]",
        r"(?<!boldsymbol\{)\\Lambda_[BW]",
        r"(?<!boldsymbol\{)\\Psi_[BW]",
        r"\\mathbf\s+b_",
        r"\\mathbf\s+w_",
        r"\\mathbf\s+s_",
        r"\\rho_",
        r"y_\{ist\}",
    )
    for path in CORE:
        issues.extend(reject(path, obsolete))

    random_slopes = ROOT / "tutorial/random-slopes.qmd"
    extension = ROOT / "analysis/extensions/SYMBOLIC-MODEL.md"
    augmented = (
        r"\mathbf{b}_{B,i}",
        r"\boldsymbol{\Sigma}^{(\mathrm{aug})}_B",
        r"\mathbf{u}_i",
        r"\mathbf{b}_i",
        r"\boldsymbol{\Sigma}_W",
    )
    issues.extend(require(random_slopes, augmented))
    issues.extend(require(extension, augmented))

    # The public specification is generated from the reviewed local source.
    public_spec = ROOT / "tutorial/downloads/SPEC.md"
    if public_spec.read_bytes() != (ROOT / "analysis/SPEC.md").read_bytes():
        issues.append("tutorial/downloads/SPEC.md: differs from analysis/SPEC.md")

    # The source pages can be correct while a stale rendered site still serves
    # the former symbols.  Make that failure observable after a render without
    # treating R object names inside rendered code blocks as mathematical drift.
    if "--rendered" in sys.argv[1:]:
        rendered_obsolete = (
            r"\\mathbf\s*\{?b_",
            r"\\mathbf\s*\{?w_",
            r"\\mathbf\s*\{?s_",
            r"\\rho_",
            r"y_\{ist\}",
            r"\\boldsymbol\\Sigma(?![_^{])",
            r"\\boldsymbol\\Lambda(?![_^{])",
            r"\\boldsymbol\\Psi(?![_^{])",
        )
        for path in RENDERED_CORE:
            if not path.is_file():
                issues.append(f"{path.relative_to(ROOT)}: missing rendered tutorial page")
            else:
                issues.extend(reject_rendered(path, rendered_obsolete))

    if issues:
        print("NOTATION_CHECK_FAIL")
        print("\n".join(issues))
        return 1
    print("NOTATION_CHECK_PASS")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
