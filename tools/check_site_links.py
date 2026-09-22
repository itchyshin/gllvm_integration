#!/usr/bin/env python3
"""Check local file targets in a rendered Quarto site without network access."""

from html.parser import HTMLParser
from pathlib import Path
from urllib.parse import unquote, urlsplit
import sys


class Links(HTMLParser):
    def __init__(self):
        super().__init__()
        self.targets = []

    def handle_starttag(self, tag, attrs):
        values = dict(attrs)
        for key in ("href", "src"):
            if key in values and values[key]:
                self.targets.append(values[key])


def missing_links(site: Path):
    missing = []
    for page in sorted(site.rglob("*.html")):
        parser = Links()
        parser.feed(page.read_text(encoding="utf-8"))
        for raw in parser.targets:
            url = urlsplit(raw)
            if url.scheme or url.netloc or not url.path:
                continue
            path = unquote(url.path)
            if path.startswith("/"):
                target = site / path.lstrip("/")
            else:
                target = page.parent / path
            if not target.exists():
                missing.append((page.relative_to(site).as_posix(), raw))
    return missing


if __name__ == "__main__":
    if len(sys.argv) != 2:
        raise SystemExit("Usage: python3 tools/check_site_links.py tutorial/_site")
    site = Path(sys.argv[1]).resolve()
    if not site.is_dir():
        raise SystemExit(f"Rendered site is missing: {site}")
    missing = missing_links(site)
    for page, raw in missing:
        print(f"MISSING {page}: {raw}")
    if missing:
        raise SystemExit(f"SITE_LINKS_FAIL: {len(missing)} missing local targets")
    print("SITE_LINKS_PASS: all rendered local file targets exist")
