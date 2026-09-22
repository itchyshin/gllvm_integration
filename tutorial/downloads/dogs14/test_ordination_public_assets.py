#!/usr/bin/env python3
"""Check dog ordination downloads for completeness and row-level leakage."""
from pathlib import Path
import re
import sys

ROOT = Path(__file__).resolve().parents[2]
FIGURES = ROOT / "tutorial" / "figures"
SENSITIVE = re.compile(
    rb"(?:dog_id|dog_identifier|individual_id|occasion_id|score_coordinate|"
    rb"fitted_score|random_effect_score|latent_dog_score)", re.I
)
LOCAL_PATH = re.compile(rb"(?:/(?:Users|private|var/folders|Volumes|home)/|[A-Za-z]:\\(?:Users|home)\\)")


def main() -> int:
    expected = [
        "dogs14-ordination-11.png", "dogs14-ordination-11.pdf",
        *(f"dogs14-ordination-r3-{tier}-{axes}.{ext}"
          for tier in ("B", "W") for axes in ("12", "13", "23")
          for ext in ("png", "pdf")),
        "dogs14-ordination-B-interactive.html",
        "dogs14-ordination-W-interactive.html",
    ]
    missing = [name for name in expected if not (FIGURES / name).is_file()]
    if missing:
        print("Missing ordination assets:", ", ".join(missing), file=sys.stderr)
        return 1
    for path in FIGURES.glob("dogs14-ordination-*"):
        if path.is_file() and path.suffix.lower() in {".html", ".png", ".pdf"}:
            data = path.read_bytes()
            if SENSITIVE.search(data):
                print(f"Possible row-level score/identifier field in {path.name}", file=sys.stderr)
                return 1
            if LOCAL_PATH.search(data):
                print(f"Local absolute path found in {path.name}", file=sys.stderr)
                return 1
    for tier in ("B", "W"):
        html = FIGURES / f"dogs14-ordination-{tier}-interactive.html"
        data = html.read_bytes()
        if b"Trait loading endpoints only" not in data:
            print(f"Interactive {tier} view lacks privacy description", file=sys.stderr)
            return 1
        dependencies = FIGURES / f"dogs14-ordination-{tier}-interactive_files"
        if not dependencies.is_dir() or not any(dependencies.rglob("plotly-latest*.js")):
            print(f"Interactive {tier} view dependencies are incomplete", file=sys.stderr)
            return 1
    downloads = ROOT / "tutorial" / "downloads" / "dogs14"
    for name in ("model_canonical_loadings.csv", "ordination_source_manifest.csv",
                 "ordination_shared_covariance_matrices.csv", "ORDINATION-README.md"):
        source = ROOT / "analysis" / "dogs14" / "results" / name
        if name == "ORDINATION-README.md":
            source = ROOT / "analysis" / "dogs14" / name
        target = downloads / name
        if not source.is_file() or not target.is_file() or source.read_bytes() != target.read_bytes():
            print(f"Stale or missing dog ordination download: {name}", file=sys.stderr)
            return 1
    print("ORDINATION PUBLIC ASSET CHECKS PASSED")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
