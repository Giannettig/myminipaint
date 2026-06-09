#!/usr/bin/env python3
"""Build data/paints.json from the MIT-licensed Arcturus5404/miniature-paints
markdown catalogue.

Source: https://github.com/Arcturus5404/miniature-paints (MIT, (c) Rick Fleuren)

Run:
    uv run scrape/build_dataset.py                  # uses ./scrape/source/
    uv run scrape/build_dataset.py --clone          # git-clone the source
    uv run scrape/build_dataset.py --src /path/to/miniature-paints

Output: ./data/paints.json
"""
from __future__ import annotations

import argparse
import json
import math
import re
import subprocess
import sys
from dataclasses import dataclass, asdict
from pathlib import Path

REPO_URL = "https://github.com/Arcturus5404/miniature-paints.git"

# Brand file → list of (output_brand_label, range_label, set_filter).
# set_filter is matched exactly against the markdown Set column.
# If set_filter is None, every paint in the file is taken with range = brand label.
BRAND_MAP: dict[str, list[tuple[str, str, str | None]]] = {
    "Citadel_Colour.md": [
        ("Citadel", "Citadel Base",       "Base"),
        ("Citadel", "Citadel Layer",      "Layer"),
        ("Citadel", "Citadel Contrast",   "Contrast"),
        ("Citadel", "Citadel Dry",        "Dry"),
        ("Citadel", "Citadel Shade",      "Shade"),
        ("Citadel", "Citadel Technical",  "Technical"),
        ("Citadel", "Citadel Air",        "Air"),
    ],
    "Vallejo.md": [
        ("Vallejo", "Vallejo Game Color",   "Game Color"),
        ("Vallejo", "Vallejo Model Color",  "Model Color"),
        ("Vallejo", "Vallejo Model Air",    "Model Air"),
        ("Vallejo", "Vallejo Game Air",     "Game Air"),
        ("Vallejo", "Vallejo Mecha Color",  "Mecha Color"),
        ("Vallejo", "Vallejo Metal Color",  "Metal Color"),
        ("Vallejo", "Vallejo Xpress Color", "Xpress Color"),
        ("Vallejo", "Vallejo Panzer Aces",  "Panzer Aces"),
    ],
    "Army_Painter.md": [
        ("Army Painter", "Army Painter Warpaints",          "Warpaints"),
        ("Army Painter", "Army Painter Warpaints Fanatic",  "Warpaints Fanatic"),
        ("Army Painter", "Army Painter Warpaints Air",      "Warpaints Air"),
        ("Army Painter", "Army Painter Speedpaint",         "Speedpaint Set"),
        ("Army Painter", "Army Painter Speedpaint 2.0",     "Speedpaint Set 2.0"),
        ("Army Painter", "Army Painter Nolzur's",           "D&D Nolzur's Marvelous Pigments"),
    ],
    "Scale75.md": [
        ("Scale75", "Scale75 ScaleColor",       "Scale Color Range"),
        ("Scale75", "Scale75 Fantasy & Games",  "Fantasy & Games Range"),
        ("Scale75", "Scale75 Warfront",         "Warfront  Range"),  # original has double space
        ("Scale75", "Scale75 Artist",           "Artist Range"),
        ("Scale75", "Scale75 Instant Colors",   "Instant Colors Range"),
        ("Scale75", "Scale75 Inktensity",       "Inktensity Range"),
        ("Scale75", "Scale75 Metal N Alchemy",  "Metal N Alchemy Range"),
    ],
    "Reaper.md": [
        # In Reaper.md the Set column carries the sub-range name directly.
        ("Reaper", "Reaper MSP Core",       "Master Series Paints Core Colors"),
        ("Reaper", "Reaper MSP Bones",      "Master Series Paints Bones"),
        ("Reaper", "Reaper MSP Pathfinder", "Master Series Paints Pathfinder"),
    ],
    "P3.md": [
        ("Privateer Press", "Formula P3",       "Privateer Press Formula P3"),
        ("Privateer Press", "Formula P3 Wash",  "Privateer Press Formula P3 Wash"),
    ],
    # AK Interactive — 3rd Gen acrylics (modern miniature line) + Real Colors Standard/Modern
    "AK.md": [
        ("AK", "AK 3rd Gen Standard",  "Standard (3rd Gen)"),
        ("AK", "AK 3rd Gen Figures",   "Figures (3rd Gen)"),
        ("AK", "AK 3rd Gen Air",       "Air (3rd Gen)"),
        ("AK", "AK 3rd Gen Metallic",  "Metallic (3rd Gen)"),
        ("AK", "AK 3rd Gen Ink",       "Ink (3rd Gen)"),
        ("AK", "AK 3rd Gen Intense",   "Intense (3rd Gen)"),
        ("AK", "AK 3rd Gen Pastel",    "Pastel (3rd Gen)"),
    ],
    "AKRC.md": [
        ("AK", "AK Real Colors Standard", "Real Colors - Standard"),
        ("AK", "AK Real Colors Modern",   "Real Colors - Modern"),
    ],
    # Monument Hobbies — Pro Acryl line, very popular for fantasy/scifi miniatures
    "Monument.md": [
        ("Monument", "Monument Pro Acryl",            "Monument Pro Acrylic Paints"),
        ("Monument", "Monument Pro Signature",        "Monument Pro Signature Series"),
        ("Monument", "Monument Pro Acryl Primer",     "Monument Pro Acrylic Primer"),
        ("Monument", "Monument Pro Acryl Wash",       "Monument Pro Acrylic Wash"),
    ],
}

HEX_RE = re.compile(r"#([0-9A-Fa-f]{6})")

# paintmyminis.de Nocturna N-Paint catalogue page (full 64 paints + 3 aux).
# Each paint tile carries inline background-color rgba(); we parse straight from HTML.
NOCTURNA_URL = "https://www.paintmyminis.de/range/nocturna-models-n-paint-acrylics"
NOCTURNA_TILE_RE = re.compile(
    r'background-color:rgba\((\d+),(\d+),(\d+),[^)]+\)[^>]*>'
    r'.*?>([A-Z]{2,3}\d+)<'              # code (NA01..NA64 or AUX01..03)
    r'.*?Nocturna Models</div>'
    r'<div[^>]*>([^<]+?)</div>',         # name
    re.DOTALL,
)


@dataclass
class Paint:
    id: str
    brand: str
    range: str
    name: str
    code: str | None
    rgb: str           # "#RRGGBB"
    lab: list[float]   # [L, a, b], D65


# ---------- color math ----------

def hex_to_rgb01(hexstr: str) -> tuple[float, float, float]:
    h = hexstr.lstrip("#")
    r, g, b = int(h[0:2], 16), int(h[2:4], 16), int(h[4:6], 16)
    return r / 255.0, g / 255.0, b / 255.0


def srgb_to_linear(c: float) -> float:
    return c / 12.92 if c <= 0.04045 else ((c + 0.055) / 1.055) ** 2.4


def rgb_to_lab(hexstr: str) -> list[float]:
    """sRGB hex → CIELAB D65."""
    r, g, b = (srgb_to_linear(x) for x in hex_to_rgb01(hexstr))
    # linear RGB → XYZ (D65)
    x = r * 0.4124564 + g * 0.3575761 + b * 0.1804375
    y = r * 0.2126729 + g * 0.7151522 + b * 0.0721750
    z = r * 0.0193339 + g * 0.1191920 + b * 0.9503041
    # normalize against D65 white point
    xn, yn, zn = 0.95047, 1.0, 1.08883
    fx, fy, fz = (_f(v / n) for v, n in ((x, xn), (y, yn), (z, zn)))
    L = 116 * fy - 16
    a = 500 * (fx - fy)
    bb = 200 * (fy - fz)
    return [round(L, 3), round(a, 3), round(bb, 3)]


def _f(t: float) -> float:
    return t ** (1 / 3) if t > 0.008856 else (7.787 * t) + 16 / 116


# ---------- parsing ----------

def parse_markdown_table(md_path: Path) -> list[dict[str, str]]:
    """Parse a single brand markdown file into a list of row dicts keyed by header."""
    lines = md_path.read_text(encoding="utf-8").splitlines()
    # find the table header (starts with `|Name|`)
    hdr_idx = next((i for i, l in enumerate(lines) if l.startswith("|Name|")), None)
    if hdr_idx is None:
        return []
    headers = [c.strip() for c in lines[hdr_idx].strip("|").split("|")]
    rows: list[dict[str, str]] = []
    for line in lines[hdr_idx + 2 :]:  # skip header separator
        if not line.startswith("|"):
            continue
        cells = [c.strip() for c in line.strip("|").split("|")]
        if len(cells) != len(headers):
            continue
        rows.append(dict(zip(headers, cells)))
    return rows


def slugify(s: str) -> str:
    s = s.lower()
    s = re.sub(r"[^a-z0-9]+", "-", s)
    return s.strip("-")


def parse_nocturna(html_path: Path) -> list[tuple[str, str, str]]:
    """Return list of (code, name, hex) from a cached paintmyminis.de Nocturna page."""
    if not html_path.exists():
        return []
    html = html_path.read_text(encoding="utf-8")
    out: list[tuple[str, str, str]] = []
    for m in NOCTURNA_TILE_RE.finditer(html):
        r, g, b, code, name = m.group(1), m.group(2), m.group(3), m.group(4), m.group(5).strip()
        hexstr = f"#{int(r):02X}{int(g):02X}{int(b):02X}"
        out.append((code, name, hexstr))
    return out


def add_paint(paints: list[Paint], seen_ids: set[str], counts: dict[str, int],
              *, brand: str, range_label: str, name: str, code: str | None, hexstr: str) -> None:
    pid = f"{slugify(brand)}-{slugify(range_label)}-{slugify(name)}"
    base_pid = pid
    suffix = 2
    while pid in seen_ids:
        pid = f"{base_pid}-{suffix}"
        suffix += 1
    seen_ids.add(pid)
    paints.append(Paint(
        id=pid, brand=brand, range=range_label, name=name,
        code=code, rgb=hexstr, lab=rgb_to_lab(hexstr),
    ))
    counts[range_label] = counts.get(range_label, 0) + 1


def build(src: Path) -> tuple[list[Paint], dict[str, int]]:
    paints: list[Paint] = []
    seen_ids: set[str] = set()
    counts: dict[str, int] = {}

    # --- Nocturna N-Paint (paintmyminis.de cached HTML) ---
    noc_html = Path(__file__).parent / "cache" / "nocturna.html"
    for code, name, hexstr in parse_nocturna(noc_html):
        add_paint(paints, seen_ids, counts,
                  brand="Nocturna", range_label="Nocturna N-Paint",
                  name=name, code=code, hexstr=hexstr)
    if "Nocturna N-Paint" not in counts:
        print("  note: no cached Nocturna HTML at scrape/cache/nocturna.html — Nocturna range skipped", file=sys.stderr)

    # --- everything else from Arcturus5404/miniature-paints markdown ---
    for filename, mappings in BRAND_MAP.items():
        path = src / "paints" / filename
        if not path.exists():
            print(f"  skip (missing): {filename}", file=sys.stderr)
            continue
        rows = parse_markdown_table(path)
        for brand, range_label, set_filter in mappings:
            for row in rows:
                if set_filter is not None and row.get("Set") != set_filter:
                    continue
                name = row.get("Name", "").strip()
                hex_cell = row.get("Hex", "")
                m = HEX_RE.search(hex_cell)
                if not name or not m:
                    continue
                hexstr = "#" + m.group(1).upper()
                code = row.get("Code") or None
                if code in ("null", "None", ""):
                    code = None
                add_paint(paints, seen_ids, counts,
                          brand=brand, range_label=range_label,
                          name=name, code=code, hexstr=hexstr)
    return paints, counts


def main() -> int:
    ap = argparse.ArgumentParser()
    ap.add_argument("--src", type=Path, default=Path(__file__).parent / "source")
    ap.add_argument("--clone", action="store_true", help="git-clone the source repo if missing")
    ap.add_argument("--out", type=Path, default=Path(__file__).parent.parent / "data" / "paints.json")
    args = ap.parse_args()

    if not args.src.exists():
        if args.clone:
            args.src.parent.mkdir(parents=True, exist_ok=True)
            print(f"cloning {REPO_URL} → {args.src}")
            subprocess.run(["git", "clone", "--depth", "1", REPO_URL, str(args.src)], check=True)
        else:
            print(f"source missing at {args.src}. Run with --clone or pass --src.", file=sys.stderr)
            return 1

    paints, counts = build(args.src)
    if not paints:
        print("no paints parsed — aborting", file=sys.stderr)
        return 2

    ranges = sorted({p.range for p in paints})
    brands = sorted({p.brand for p in paints})
    payload = {
        "source": "github.com/Arcturus5404/miniature-paints (MIT, (c) Rick Fleuren)",
        "ranges": ranges,
        "brands": brands,
        "paints": [asdict(p) for p in paints],
    }

    args.out.parent.mkdir(parents=True, exist_ok=True)
    serialized = json.dumps(payload, ensure_ascii=False, separators=(",", ":"))
    args.out.write_text(serialized)

    # Also emit a JS wrapper so index.html works straight from file:// (no fetch).
    js_out = args.out.with_suffix(".js")
    js_out.write_text("window.PAINTS_DATA=" + serialized + ";\n")

    print(f"wrote {args.out} and {js_out.name} — {len(paints)} paints across {len(ranges)} ranges, {len(brands)} brands")
    for r in sorted(counts, key=lambda k: -counts[k]):
        print(f"  {counts[r]:>4}  {r}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
