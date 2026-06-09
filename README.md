# MyMiniPaint

*The painter's single-page color brain for miniatures.*

Type any paint name from any major hobby brand and instantly see its equivalent
across 34 ranges (Citadel, Vallejo, Army Painter, Scale75, Reaper, Privateer
Press P3 — including Nocturna Models, Speedpaint, Warpaints Fanatic, Reaper MSP
Bones/Core/Pathfinder, Scale75 ScaleColor and more). Filter to just the brands
you actually own. Pick your base colors and the page builds a complete
**shadow → midtone → highlight ladder** using real SKUs from your active
brand set — no guessing, no color-theory triads detached from what's on the
shelf.

ΔE-2000 color science under the hood. Zero install. Two static files. Works
offline once loaded.

## Why this exists

Existing tools each cover one corner:

| Tool | Conversion | Palette | Shade/Highlight | Multi-brand | Offline single page |
|------|:--:|:--:|:--:|:--:|:--:|
| paintRack | ✓ | ✗ | ✗ | ✓ | mobile only |
| Paint Vault | ✓ | ✗ | ✗ | ✓ | web+mobile (login) |
| MiniPaintFinder | ✓ (image) | ✗ | ✗ | ✓ | web |
| ArmyCrafter | ✓ | ✗ | ✗ | ✓ | web |
| Citadel Colour app | ✗ | partial | ✓ | GW only | mobile only |
| HobbyPaintFinder | ✓ | random | ✗ | ✓ | web |
| Coolors / Paletton | ✗ | ✓ (generic) | ✗ | n/a | web |
| **MyMiniPaint** | **✓ ΔE-2000** | **✓ saved** | **✓ brand-bound** | **✓ filterable** | **✓ static HTML** |

The defensible wedge is the **brand-bound shadow/highlight ladder** — every
other tool either gives you generic theory colors or GW-only ladders. Here,
the ladder snaps to real Vallejo / Scale75 / Reaper SKUs the painter
actually buys.

## Features

1. **Lookup & translate** — fuzzy paint-name search (typos welcome, e.g.
   "mefiston" → Mephiston Red). Shows the best match plus all equivalents
   across other ranges sorted by ΔE-2000. Adjustable threshold slider.
2. **Palette builder** — up to 6 slots, persisted in `localStorage`. Add from
   any search row with one click. Export as JSON or swatch PNG.
3. **Shadow / highlight ladder** — for each palette entry, the page shifts
   L±k in LAB space and finds the nearest real paint in your active brand
   set. Contrast slider for subtle (ΔL 5) vs. aggressive (ΔL 25) intensity.
4. **App-wide brand filter** — multi-select chips, persisted. Restrict every
   panel to "only GW", "GW + Vallejo", or any subset.

## Running

The whole app is one HTML file plus a generated JS data bundle. Two ways:

**A. Static server (recommended):**

```sh
python3 -m http.server 5273
# then open http://localhost:5273
```

**B. Open from disk:** double-click `index.html`. Works because the data is
loaded as a `<script>` (no `fetch()`, so file:// origin restrictions don't bite).

## Rebuilding the dataset

Data comes from the MIT-licensed
[Arcturus5404/miniature-paints](https://github.com/Arcturus5404/miniature-paints)
catalogue maintained by Rick Fleuren (Miniature Painter Pro).

```sh
# first time only — clone the source
python3 scrape/build_dataset.py --clone

# subsequent runs (uses scrape/source/)
python3 scrape/build_dataset.py
```

Output: `data/paints.json` (canonical) + `data/paints.js` (browser-loadable
wrapper). ~480 KB raw, ~120 KB gzipped, 2728 paints across 34 ranges.

## Architecture

```
┌──────────────────────────┐         ┌─────────────────────────────┐
│ scrape/build_dataset.py  │ ──────▶ │ data/paints.{json,js}       │ ──┐
│ (markdown → JSON)        │         └─────────────────────────────┘   │
└──────────────────────────┘                                           ▼
                                                              ┌────────────────┐
                                                              │  index.html    │
                                                              │  (all UI + JS) │
                                                              └────────────────┘
```

- `index.html` — vanilla JS, no framework, no build step. CIELAB conversion +
  ΔE-2000 + Levenshtein fuzzy search all in-page (~150 LOC).
- `scrape/build_dataset.py` — parses markdown tables from
  Arcturus5404/miniature-paints into a normalized `{ id, brand, range, name,
  code, rgb, lab }` schema.
- `data/paints.json` — canonical artifact, committed.
- `data/paints.js` — same bytes wrapped in `window.PAINTS_DATA=...` so the
  page works from `file://`.

## Attribution

Paint catalogue data © Rick Fleuren / [Miniature Painter
Pro](https://miniaturepainterpro.app/), MIT-licensed via
[Arcturus5404/miniature-paints](https://github.com/Arcturus5404/miniature-paints).

App code and color science: MIT.

## Out of scope (deliberate)

- No login, accounts, or cloud sync.
- No inventory/wishlist tracker (paintRack already does this well).
- No image-to-paint picker (MiniPaintFinder already does this).
- No mobile-native build — responsive HTML only.
