#!/usr/bin/env python3
"""
Writes docs/character_tables.json from the replacement table in the sources.

Usage:
    python3 scripts/generate_character_tables.py
"""
import json
import re
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
TRANSLIT = ROOT / "src" / "str" / "internal" / "translit.gleam"
OUT = ROOT / "docs" / "character_tables.json"

ENTRY_RE = re.compile(r'^\s*"([^"]+)" -> "([^"]*)"$', re.MULTILINE)


def main() -> None:
    entries = ENTRY_RE.findall(TRANSLIT.read_text(encoding="utf-8"))
    if not entries:
        raise SystemExit(f"No replacements found in {TRANSLIT.relative_to(ROOT)}")

    data = {
        "version": "2.0",
        "generator": "scripts/generate_character_tables.py",
        "replacements": [{"from": char, "to": ascii} for char, ascii in entries],
    }
    OUT.write_text(
        json.dumps(data, ensure_ascii=False, indent=2, sort_keys=True) + "\n",
        encoding="utf-8",
    )
    print(f"Wrote {len(entries)} replacements to {OUT.relative_to(ROOT)}")


if __name__ == "__main__":
    main()
