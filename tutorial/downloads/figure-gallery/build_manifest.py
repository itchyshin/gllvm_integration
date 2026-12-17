#!/usr/bin/env python3
"""Write a stable checksum and row-count manifest for figure-gallery inputs."""

from __future__ import annotations

import csv
import hashlib
from pathlib import Path

HERE = Path(__file__).resolve().parent
DATA = HERE / "data"

DESCRIPTIONS = {
    "charr-trait-key.csv": "Five readable Arctic charr trait labels in figure order.",
    "charr-correlations.csv": "All 20 between- and within-fish correlation estimates and percentile limits from 383 retained refits.",
    "charr-communalities.csv": "Between- and within-fish communality estimates and percentile limits from 383 retained refits.",
    "charr-repeatability.csv": "Five repeatability estimates and percentile limits from 383 retained refits.",
    "charr-ordination-coordinates.csv": "ID-free, separately rotated between- and within-fish score coordinates for the 1,185-fish, two-occasion teaching data.",
    "charr-ordination-loadings.csv": "Five trait loadings at each level after separate varimax rotations.",
    "dogs-trait-key.csv": "Ten dog trait labels in the Figure 3 order.",
    "dogs-correlations.csv": "All 90 between- and within-dog correlation estimates and paired percentile limits; 1,095 retained refits.",
    "dogs-figure4-trait-key.csv": "Ten numeric figure labels and readable dog trait names.",
    "dogs-figure4-scores-id-free.csv": "ID-free, independently shuffled conditional score coordinates for 100 dogs and 900 annual records; treat as pseudonymous derived data.",
    "dogs-figure4-loadings.csv": "Three-axis between- and within-dog loadings after separate varimax rotations.",
    "dogs-figure4-communalities.csv": "Between- and within-dog communality estimates and paired percentile limits; 1,095 retained refits.",
    "dogs-figure4-repeatability.csv": "Ten repeatability estimates and paired percentile limits; 1,095 retained refits.",
}


def sha256(path: Path) -> str:
    digest = hashlib.sha256()
    with path.open("rb") as stream:
        for block in iter(lambda: stream.read(1024 * 1024), b""):
            digest.update(block)
    return digest.hexdigest()


files = sorted(path for path in DATA.glob("*.csv") if path.name != "manifest.csv")
if {path.name for path in files} != set(DESCRIPTIONS):
    raise SystemExit("Figure-gallery CSV inventory differs from the documented inventory")

manifest = DATA / "manifest.csv"
with manifest.open("w", newline="", encoding="utf-8") as stream:
    writer = csv.DictWriter(
        stream,
        fieldnames=["file", "rows", "sha256", "description", "privacy_note"],
        lineterminator="\n",
    )
    writer.writeheader()
    for path in files:
        with path.open(newline="", encoding="utf-8-sig") as csv_stream:
            rows = sum(1 for _ in csv.DictReader(csv_stream))
        writer.writerow(
            {
                "file": path.name,
                "rows": rows,
                "sha256": sha256(path),
                "description": DESCRIPTIONS[path.name],
                "privacy_note": (
                    "Pseudonymous derived dog data; ID-free does not mean anonymous."
                    if path.name == "dogs-figure4-scores-id-free.csv"
                    else "No individual identity column is included."
                    if path.name.startswith("dogs-")
                    else "No individual identity column is included."
                ),
            }
        )

print(f"Wrote {manifest.relative_to(HERE)} with {len(files)} input files.")
