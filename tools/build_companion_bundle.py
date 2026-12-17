#!/usr/bin/env python3
"""Package the files used by the current Behavioural Syndromes lessons."""
from pathlib import Path
from zipfile import ZIP_DEFLATED, ZipFile

ROOT = Path(__file__).resolve().parents[1]
TUTORIAL = ROOT / "tutorial"
OUTPUT = TUTORIAL / "downloads/reproduction.zip"

DOWNLOAD_FILES = (
    "DATA-AVAILABILITY.md",
    "ORDINATION-SYMBOLIC-ALIGNMENT.md",
    "README-own-data.md",
    "charr-nine-data-audit.csv",
    "compare-fresh-points.R",
    "read-fresh-fit.R",
    "dogs-ten-data-audit.csv",
    "make-ordination-teaching.R",
    "ordination-teaching-data.csv",
    "ordination-teaching-truth.csv",
    "own_data_starter.R",
    "red-knots-six-data-audit.csv",
    "render_teaching_diagram.R",
    "software_versions.txt",
)
DOWNLOAD_DIRS = ("bootstrap/main-examples", "charr", "dogs-main-ten", "extensions", "figure-gallery")
LEGACY_LESSONS = {"dogs.qmd", "dogs-fourteen.qmd"}


def download_paths() -> set[Path]:
    downloads = TUTORIAL / "downloads"
    paths = {downloads / name for name in DOWNLOAD_FILES}
    for name in DOWNLOAD_DIRS:
        paths.update(path for path in (downloads / name).rglob("*")
                     if path.is_file() and path.suffix in {".csv", ".gz", ".md", ".pdf", ".png", ".py", ".R"})
    return paths


def bundle_paths() -> set[Path]:
    paths = download_paths()
    paths.update(ROOT / name for name in ("README.md", "LICENSE", "analysis/extensions/random-slopes.R"))
    paths.update(TUTORIAL / name for name in ("_quarto.yml", "styles.css", "references.bib"))
    paths.update(path for path in TUTORIAL.glob("*.qmd") if path.name not in LEGACY_LESSONS)
    paths.update(path for path in (TUTORIAL / "data").iterdir()
                 if path.suffix in {".csv", ".md", ".R", ".xlsx"})
    figures = TUTORIAL / "figures"
    for pattern in ("extensions/*", "figure-gallery/*", "ordination-rank-*", "red-knots-intercept-*",
                    "two-level-teaching.*"):
        paths.update(path for path in figures.glob(pattern) if path.suffix in {".png", ".pdf"})
    return paths


def main() -> None:
    files = bundle_paths()
    with ZipFile(OUTPUT, "w", compression=ZIP_DEFLATED) as archive:
        for source in sorted(files):
            archive.write(source, source.relative_to(ROOT).as_posix())
    with ZipFile(OUTPUT) as archive:
        if archive.testzip() is not None:
            raise RuntimeError("Corrupt reproduction ZIP")
    print(f"BUNDLE_PASS: {len(files)} files for the current tutorial")


if __name__ == "__main__":
    main()
