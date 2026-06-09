"use strict";

// MyMiniPaint shared core — loaded by both index.html and browse.html.
// Exposes: state, ALL_PAINTS, BRANDS, RANGES_BY_BRAND, byId,
//          deltaE2000, fuzzy search, nearest equivalents, el(), paintRow(), paintTile(),
//          pickLabelColor(), brand filter & threshold init, palette functions.

// ============================================================
// Data + state
// ============================================================
const STORE_KEY = "myminipaint.state.v3";
const ALL_PAINTS = window.PAINTS_DATA.paints;
const BRANDS = window.PAINTS_DATA.brands;
const RANGES_BY_BRAND = new Map();
for (const p of ALL_PAINTS) {
  if (!RANGES_BY_BRAND.has(p.brand)) RANGES_BY_BRAND.set(p.brand, new Set());
  RANGES_BY_BRAND.get(p.brand).add(p.range);
}
for (const [b, set] of RANGES_BY_BRAND) RANGES_BY_BRAND.set(b, [...set].sort());

const byId = new Map(ALL_PAINTS.map(p => [p.id, p]));

const state = loadState() || defaultState();
function defaultState() {
  return {
    brands: new Set(BRANDS),
    threshold: 5,
    contrast: 15,
    selectedPaintId: null,
    compareWithId: null,
    shadowStyle: "warm",
    colorFamily: null,               // one of COLOR_FAMILIES[*].id or null
    paintType: null,                 // "metallic" | "ink" | "wash" | null
    browseBrand: "Citadel",
    browseRange: "Citadel Base",
  };
}
function saveState() {
  localStorage.setItem(STORE_KEY, JSON.stringify({
    brands: [...state.brands],
    threshold: state.threshold,
    contrast: state.contrast,
    selectedPaintId: state.selectedPaintId,
    compareWithId: state.compareWithId,
    shadowStyle: state.shadowStyle,
    colorFamily: state.colorFamily,
    paintType: state.paintType,
    browseBrand: state.browseBrand,
    browseRange: state.browseRange,
  }));
}
function loadState() {
  try {
    const raw = localStorage.getItem(STORE_KEY);
    if (!raw) return null;
    const o = JSON.parse(raw);
    return {
      brands: new Set(o.brands || BRANDS),
      threshold: o.threshold ?? 5,
      contrast: o.contrast ?? 15,
      selectedPaintId: o.selectedPaintId || null,
      compareWithId: o.compareWithId || null,
      shadowStyle: o.shadowStyle || "warm",
      colorFamily: o.colorFamily || null,
      paintType: o.paintType || null,
      browseBrand: o.browseBrand || "Citadel",
      browseRange: o.browseRange || "Citadel Base",
    };
  } catch { return null; }
}

// Page hook: each page registers callbacks to re-render itself when shared state
// (brands, threshold, palette) changes.
const pageHooks = { onBrandsOrThresholdChange: [], onSelectionChange: [] };
function onBrandsOrThresholdChange(fn) { pageHooks.onBrandsOrThresholdChange.push(fn); }
function onSelectionChange(fn) { pageHooks.onSelectionChange.push(fn); }
function fireBrandsOrThreshold() { pageHooks.onBrandsOrThresholdChange.forEach(f => f()); }
function fireSelection() { pageHooks.onSelectionChange.forEach(f => f()); }

// ============================================================
// Color math: ΔE-2000
// ============================================================
function deltaE2000(lab1, lab2) {
  const [L1, a1, b1] = lab1;
  const [L2, a2, b2] = lab2;
  const avgL = (L1 + L2) / 2;
  const C1 = Math.hypot(a1, b1), C2 = Math.hypot(a2, b2);
  const avgC = (C1 + C2) / 2;
  const G = 0.5 * (1 - Math.sqrt(Math.pow(avgC, 7) / (Math.pow(avgC, 7) + Math.pow(25, 7))));
  const a1p = (1 + G) * a1, a2p = (1 + G) * a2;
  const C1p = Math.hypot(a1p, b1), C2p = Math.hypot(a2p, b2);
  const avgCp = (C1p + C2p) / 2;
  const h1p = (Math.atan2(b1, a1p) * 180 / Math.PI + 360) % 360;
  const h2p = (Math.atan2(b2, a2p) * 180 / Math.PI + 360) % 360;
  const avgHp = Math.abs(h1p - h2p) > 180 ? (h1p + h2p + 360) / 2 : (h1p + h2p) / 2;
  const T = 1
    - 0.17 * Math.cos((avgHp - 30) * Math.PI / 180)
    + 0.24 * Math.cos((2 * avgHp) * Math.PI / 180)
    + 0.32 * Math.cos((3 * avgHp + 6) * Math.PI / 180)
    - 0.20 * Math.cos((4 * avgHp - 63) * Math.PI / 180);
  let dhp = h2p - h1p;
  if (dhp > 180) dhp -= 360; else if (dhp < -180) dhp += 360;
  const dLp = L2 - L1;
  const dCp = C2p - C1p;
  const dHp = 2 * Math.sqrt(C1p * C2p) * Math.sin(dhp * Math.PI / 360);
  const Sl = 1 + (0.015 * Math.pow(avgL - 50, 2)) / Math.sqrt(20 + Math.pow(avgL - 50, 2));
  const Sc = 1 + 0.045 * avgCp;
  const Sh = 1 + 0.015 * avgCp * T;
  const dTheta = 30 * Math.exp(-Math.pow((avgHp - 275) / 25, 2));
  const Rc = 2 * Math.sqrt(Math.pow(avgCp, 7) / (Math.pow(avgCp, 7) + Math.pow(25, 7)));
  const Rt = -Rc * Math.sin(2 * dTheta * Math.PI / 180);
  return Math.sqrt(
    Math.pow(dLp / Sl, 2)
    + Math.pow(dCp / Sc, 2)
    + Math.pow(dHp / Sh, 2)
    + Rt * (dCp / Sc) * (dHp / Sh)
  );
}

// ============================================================
// Fuzzy search
// ============================================================
function normalize(s) { return s.toLowerCase().replace(/[^a-z0-9 ]+/g, " ").trim(); }
function fuzzyScore(query, target) {
  if (!query) return 0;
  const q = normalize(query), t = normalize(target);
  if (t.includes(q)) return 100 - (t.length - q.length) * 0.5;
  const qTokens = q.split(/\s+/).filter(Boolean);
  const tTokens = t.split(/\s+/).filter(Boolean);
  let s = 0;
  for (const qt of qTokens) {
    let best = 0;
    for (const tt of tTokens) {
      if (tt.includes(qt)) best = Math.max(best, 40 + qt.length);
      else if (qt.length >= 3 && tt.startsWith(qt.slice(0, 3))) best = Math.max(best, 20);
      else {
        const d = levenshtein(qt, tt);
        const sim = 1 - d / Math.max(qt.length, tt.length, 1);
        if (sim > 0.55) best = Math.max(best, sim * 30);
      }
    }
    s += best;
  }
  return s;
}
function levenshtein(a, b) {
  if (a === b) return 0;
  if (!a.length) return b.length;
  if (!b.length) return a.length;
  const v0 = new Array(b.length + 1), v1 = new Array(b.length + 1);
  for (let i = 0; i <= b.length; i++) v0[i] = i;
  for (let i = 0; i < a.length; i++) {
    v1[0] = i + 1;
    for (let j = 0; j < b.length; j++) {
      const cost = a[i] === b[j] ? 0 : 1;
      v1[j + 1] = Math.min(v1[j] + 1, v0[j + 1] + 1, v0[j] + cost);
    }
    for (let j = 0; j <= b.length; j++) v0[j] = v1[j];
  }
  return v1[b.length];
}

// Name search — brand-agnostic by default so painters can find any paint they
// type. Optional family / type filters apply on top.
function searchPaints(query, opts = {}) {
  const limit = opts.limit ?? 8;
  const restrictToBrands = opts.restrictToBrands === true;
  const family = opts.family || null;
  const type = opts.type || null;
  if (!query) return [];
  const out = [];
  for (const p of ALL_PAINTS) {
    if (restrictToBrands && !state.brands.has(p.brand)) continue;
    if (family && !p.families.includes(family)) continue;
    if (type && p.type !== type) continue;
    const codeHit = p.code && p.code.toLowerCase().startsWith(query.toLowerCase());
    let s = fuzzyScore(query, p.name);
    if (codeHit) s = Math.max(s, 90);
    if (s > 18) out.push([s, p]);
  }
  out.sort((a, b) => b[0] - a[0]);
  return out.slice(0, limit).map(x => x[1]);
}

// Always returns the closest matches in active brands, sorted by ΔE asc.
// Threshold is a *soft* visual cutoff (used by the UI to tier the ΔE pill);
// we still surface a minimum number of closest paints so the painter never
// sees an empty alternatives list, even for an outlier paint. When multiple
// brands are active, the list is post-processed so EVERY active brand
// contributes at least one entry (its closest match) — otherwise a brand
// with many close paints can crowd out the others entirely.
function nearestEquivalents(paint, opts = {}) {
  const limit = opts.limit ?? 20;
  const minResults = opts.minResults ?? 8;
  const excludeRange = opts.excludeRange === true;
  const ensureBrandCoverage = opts.ensureBrandCoverage !== false;
  const out = [];
  for (const p of ALL_PAINTS) {
    if (p.id === paint.id) continue;
    if (!state.brands.has(p.brand)) continue;
    if (excludeRange && p.range === paint.range) continue;
    out.push([deltaE2000(paint.lab, p.lab), p]);
  }
  out.sort((a, b) => a[0] - b[0]);
  const threshold = opts.threshold ?? state.threshold;
  let cut = out.findIndex(([de]) => de > threshold);
  if (cut === -1) cut = out.length;
  const take = Math.min(limit, Math.max(cut, minResults));
  const primary = out.slice(0, take).map(([de, p]) => ({ paint: p, de, brandTop: false }));

  // Brand-coverage pass: ensure each active brand with at least one candidate
  // shows up. If a brand is missing from `primary`, append its closest match
  // (flagged so the UI can label it "closest in <brand>").
  if (ensureBrandCoverage && state.brands.size > 1) {
    const presentBrands = new Set(primary.map(r => r.paint.brand));
    for (const brand of state.brands) {
      if (presentBrands.has(brand)) continue;
      const top = out.find(([, p]) => p.brand === brand);
      if (top) primary.push({ paint: top[1], de: top[0], brandTop: true });
    }
  }
  return primary;
}

// ============================================================
// Color families — semantic groups for "show me all X" filtering.
// Categorization is derived from LAB (lightness, chroma, hue angle).
// A paint can belong to multiple families (e.g. "flesh" + "orange").
// ============================================================
const COLOR_FAMILIES = [
  // ordered for display; first cell = swatch color shown on the chip
  { id: "red",    label: "red",    swatch: "#C8252C" },
  { id: "orange", label: "orange", swatch: "#E07B25" },
  { id: "yellow", label: "yellow", swatch: "#F1C232" },
  { id: "green",  label: "green",  swatch: "#3F8A2F" },
  { id: "teal",   label: "teal",   swatch: "#2E8C8E" },
  { id: "blue",   label: "blue",   swatch: "#2456B0" },
  { id: "purple", label: "purple", swatch: "#6E37A4" },
  { id: "pink",   label: "pink",   swatch: "#D464A3" },
  { id: "brown",  label: "brown",  swatch: "#6B4423" },
  { id: "flesh",  label: "flesh",  swatch: "#D9A988" },
  { id: "white",  label: "white",  swatch: "#FAFAFA" },
  { id: "black",  label: "black",  swatch: "#1A1A1A" },
  { id: "grey",   label: "grey",   swatch: "#8C8C8C" },
];

function familiesOf(paint) {
  const [L, a, b] = paint.lab;
  const C = Math.hypot(a, b);
  const h = (Math.atan2(b, a) * 180 / Math.PI + 360) % 360;

  // The PRIMARY family — exactly one — controls display sort and the implicit
  // "what is this paint?" answer. Browns and flesh take precedence over the
  // bright-hue families so a dark warm paint like Brown Beast Ink doesn't
  // pollute the "yellow" filter. SECONDARY tags (appended after primary) let
  // boundary paints surface under adjacent chips too: a hot-magenta paint that
  // primary-classifies as "red" still appears in the "pink" filter because
  // hobby painters recognise it as both.
  let primary;
  // Neutrals first
  if (L < 22 && C < 18) primary = "black";
  else if (L > 88 && C < 12) primary = "white";
  else if (C < 8)            primary = "grey";

  // Brown — two zones reflecting the actual painter taxonomy:
  //
  //  ZONE 1 (red-hue browns): h 10–50, low L, MUST be desaturated (C < 35).
  //    This catches Mournfang Brown (h=36, C=33) but leaves Khorne Red (h=35,
  //    C=50) and Wild Rider Red in the "red" family.
  //
  //  ZONE 2 (yellow-hue browns): h 50–90, low L, ANY chroma. A dark yellow
  //    paint *is* a brown — pure dark yellows don't exist as pigment.
  else if (h >= 10 && h < 50  && L < 55 && C >= 8 && C < 35) primary = "brown";
  else if (h >= 50 && h < 105 && L < 55 && C >= 8)           primary = "brown";

  // Flesh / skin tones: warm hue, mid-to-high L, moderate chroma.
  // The chroma cap (C ≤ 50) protects saturated yellows like Averland Sunset
  // from being misclassified as flesh.
  else if (h >= 18 && h <= 85 && L >= 55 && L <= 86 && C >= 12 && C <= 50) primary = "flesh";

  // Hue families. Boundaries calibrated against actual paint LAB data:
  //   - "red" cluster h ≈ 32–40°
  //   - "orange" h ≈ 50–70°
  //   - "yellow" h ≈ 80–100°
  //   - "pink/magenta" h ≈ 290–360°
  else if (C >= 12) {
    if (h >= 340 || h < 15) primary = L < 45 ? "red" : "pink";
    else if (h < 50)  primary = "red";
    else if (h < 80)  primary = "orange";
    else if (h < 105) primary = "yellow";
    else if (h < 170) primary = "green";
    else if (h < 200) primary = "teal";
    // Real hobby-paint blue pigments cluster at h ≈ 280–300, NOT 200–260 like
    // the textbook colour wheel — Kantor Blue (h=298), Macragge Blue (~h=290),
    // Ultramarines (h=294) all live here. Extending the blue range up to 305.
    else if (h < 305) primary = "blue";
    // The 305–315° band is split: real purples sit at moderate chroma here,
    // but super-saturated electric/navy blues (Thunder Blue C=124, Kingdom
    // Blue C=66) also land here because their tiny red component pushes hue
    // past 305. High chroma (C ≥ 65) rescues them as blue.
    else if (h < 315 && C >= 65) primary = "blue";
    // Purple/pink tiebreaker — dark+chromatic = purple, light = pink.
    else if (h < 340) primary = L < 45 ? "purple" : "pink";
    else primary = "pink";          // unreachable but safe
  } else {
    primary = "grey";
  }

  const families = [primary];

  // Secondary tags — boundary cases that visually belong in MORE than one
  // bucket. Hobby painters recognise these names: "hot pink" for saturated
  // magenta-reds, "blurple" for violet-tinted blues (Kingdom Blue, Thunder
  // Blue, Ghost Blue), "plum/mauve" for dark cool-warm tones. Without these
  // tags, filtering to "pink" or "purple" hides catalogue entries the painter
  // would happily reach for. Each rule is additive — never overrides primary.

  // Rule 1 — hot-pink rescue: saturated warm-hue reds with L >= 35 and C >= 50.
  //   Catches Demon Red (#C9024E, h=13, L=43, C=71) — visually hot magenta-pink.
  //   Khorne Red and similar mid-brights stay red-only (Khorne C ≈ 44 < 50).
  if (primary === "red" && (h >= 340 || h < 15) && L >= 35 && C >= 50) {
    families.push("pink");
  }
  // Rule 1b — magenta rescue for saturated purples: Red Purple (#990283,
  //   h=335, L=35, C=70) reads as pink-purple to most painters; tag it pink.
  if (primary === "purple" && L >= 30 && C >= 55 && h >= 320 && h < 340) {
    families.push("pink");
  }
  // Rule 2 — blurple rescue: only the genuinely VIOLET-leaning blues also tag
  //   PURPLE — the vivid electric blue-violets (Kingdom Blue C=66, Thunder
  //   Blue C=124, Ghost Blue C=74). The discriminator is high chroma at the
  //   purple end: classic navy/ultramarine/cobalt blues (Ultramarines C=34,
  //   Kantor C=43, Altdorf Guard C=50, Storm Blue C=45, Oxford C=55) sit at
  //   the same hue but lower chroma and must stay blue-only — a painter does
  //   NOT expect Ultramarines Blue under the purple chip. Requiring C >= 60
  //   keeps the purple filter clean while still surfacing true blurples.
  if (primary === "blue" && h >= 295 && C >= 60) {
    families.push("purple");
  }
  // Rule 3 — plum/mauve rescue: dark paints (L < 32) with chromatic hue in
  //   the cool-warm band (h 300–355) read as purple-tinted, but the BLACK or
  //   RED rule swallowed them. Tag them PURPLE too — catches Nocturne Skin
  //   (L=21, h=342, primary=black) and Crimson Hell (L=11, h=350, primary=red).
  if ((primary === "black" || primary === "red" || primary === "brown") &&
      L < 32 && C >= 12 && h >= 300 && h <= 355) {
    if (!families.includes("purple")) families.push("purple");
  }

  // Rule 4 — flesh-tone rescue. The primary flesh box (h 18–85, L 55–86, C
  //   12–50) is tight to protect saturated yellows and pale cremes from
  //   leaking in. But manufacturer "flesh"/"skin" paints extend past those
  //   bounds in three directions:
  //     - saturated bright peaches at warm hue (Gnome Flesh C=53 h=50,
  //       Sunny Skin Tone C=60 h=64) → leak into red/orange
  //     - very pale fleshes (Northern Flesh L=92, Pale Flesh Vallejo L=89,
  //       Pale Flesh Reaper L=87, Elven Flesh L=88) → leak into white/orange
  //     - pinker fleshes near h=12-18 → leak into red
  //
  //   Two-zone box so saturated yellow-ochres (Zamesi Desert h=80 C=69,
  //   Yellow Ochre h=80 C=57, Auric Armour Gold h=81 C=64) DON'T get tagged:
  //     - warm zone h 12-65: C up to 65 allowed (catches saturated peaches)
  //     - yellower zone h 65-85: C capped at 40 (real fleshes have C≤40 here;
  //       above 40 it's an ochre/gold, not a skin tone)
  //   L floor matches the primary flesh rule (≥55) so darker browns/metallics
  //   like Balthasar Gold (L=51) and Deathclaw Brown (L=48) don't leak in.
  const inWarmFleshZone   = (h >= 12 && h < 65)  && C >= 8 && C <= 65;
  const inYellowFleshZone = (h >= 65 && h <= 85) && C >= 8 && C <= 40;
  if (primary !== "flesh" && L >= 55 && L <= 95 && (inWarmFleshZone || inYellowFleshZone)) {
    families.push("flesh");
  }

  // Rule 5 — pale-pink rescue. Very pale warm cremes (Northern Flesh, Pearl
  //   Skin, Pale Pink) read as "pinkish white" to the painter even when
  //   primary-classified as white. High L (>= 82), low-to-moderate chroma,
  //   warm-zone hue → secondary "pink" tag.
  if (primary !== "pink" && L >= 82 && C >= 6 && C <= 25 && (h >= 0 && h <= 60 || h >= 340)) {
    families.push("pink");
  }

  return families;
}

// Pre-compute and attach family list to each paint once (read-only, fast).
for (const p of ALL_PAINTS) p.families = familiesOf(p);

// ============================================================
// Paint TYPE (base / metallic / ink / wash). Used by the mixer so we never
// suggest combining e.g. a metallic with a base — the resulting wet mix loses
// the metallic flake effect, and inks are too translucent to behave like an
// opaque ingredient. Mix ingredients are restricted to the same type as the
// paint being matched.
// ============================================================
const WASH_RANGE_RE = /(wash|shade|contrast|xpress|quickshade)/i;
const METALLIC_RANGE_RE = /(metal|alchemy)/i;
const INK_RANGE_RE = /(inktensity|^ink$|\sink$)/i;
const METALLIC_NAME_RE = /\b(silver|gold|bronze|copper|brass|chrome|mithril|adamantine|gunmetal|pewter|platinum|tin|leadbelcher|ironbreaker|stormhost|liberator|retributor|sycorax|hashut|balthasar|brass scorpion|runefang|auric armour|necron compound|runelord|stormcast bronze)\b/i;
const NOCTURNA_METALLIC_NAMES = new Set([
  "Old Brass", "Dwarf Shield", "Copper Coin", "Runic Gold", "Golden Shine",
  "Heavy Armour", "Iron Fist", "Silver Blade",
]);
const INK_NAME_RE = /\bink\b/i;

function classifyPaint(p) {
  const range = p.range || "";
  const name = p.name || "";
  // Ink first — many ink ranges live inside otherwise mixed ranges, so name wins.
  if (INK_NAME_RE.test(name) || INK_RANGE_RE.test(range)) return "ink";
  if (WASH_RANGE_RE.test(range)) return "wash";
  if (METALLIC_RANGE_RE.test(range)) return "metallic";
  if (NOCTURNA_METALLIC_NAMES.has(name)) return "metallic";
  if (METALLIC_NAME_RE.test(name)) return "metallic";
  return "base";
}
for (const p of ALL_PAINTS) p.type = classifyPaint(p);

// Allowed "companion" types for a mix, given the source paint's type and the
// direction we're moving in the value scale. Encodes the painter's actual
// workflow: metallics get glazed with dark inks/washes for shadows and
// brightened with a tiny amount of white base for highlights; non-metallic
// bases can be shadowed with washes/inks but highlights stay pure base.
function companionTypesFor(baseType, direction) {
  if (baseType === "metallic") {
    return direction === "shadow"    ? ["ink", "wash"]
         : direction === "highlight" ? ["base"]
         : [];
  }
  if (baseType === "base") {
    return direction === "shadow"    ? ["ink", "wash"]
         : [];                                       // highlight: same-type only
  }
  return [];                                          // ink/wash bases: no companions
}

// Generic listing: returns all paints matching the given (optional) family and
// type filters. Brand filter applies by default for browsing — when the user
// picks a chip without typing a name, they want to see paints from brands they
// actually own. The opt-out exists for searches where we always want every
// brand surfaced.
function listPaintsByFilter(opts = {}) {
  const family = opts.family || null;
  const type = opts.type || null;
  const respectBrandFilter = opts.respectBrandFilter !== false;   // default true
  const out = [];
  for (const p of ALL_PAINTS) {
    if (respectBrandFilter && !state.brands.has(p.brand)) continue;
    if (family && !p.families.includes(family)) continue;
    if (type && p.type !== type) continue;
    out.push(p);
  }
  out.sort((a, b) => a.lab[0] - b.lab[0]);
  return out;
}
// Back-compat alias for any older call sites.
function paintsInFamily(familyId, opts = {}) {
  return listPaintsByFilter({ family: familyId, ...opts });
}

// Reads a File/Blob, downscales to maxWidth, and returns a JPEG data URL.
// Keeps localStorage size manageable (~50–150 KB per saved recipe photo).
function downscaleImageToDataURL(fileOrBlob, opts = {}) {
  const maxWidth = opts.maxWidth ?? 900;
  const quality  = opts.quality  ?? 0.82;
  return new Promise((resolve, reject) => {
    const reader = new FileReader();
    reader.onload = () => {
      const img = new Image();
      img.onload = () => {
        const scale = Math.min(1, maxWidth / img.naturalWidth);
        const w = Math.round(img.naturalWidth * scale);
        const h = Math.round(img.naturalHeight * scale);
        const canvas = document.createElement("canvas");
        canvas.width = w; canvas.height = h;
        canvas.getContext("2d").drawImage(img, 0, 0, w, h);
        resolve(canvas.toDataURL("image/jpeg", quality));
      };
      img.onerror = reject;
      img.src = reader.result;
    };
    reader.onerror = reject;
    reader.readAsDataURL(fileOrBlob);
  });
}

// ΔE → quality tier used for the colored pill.
function deltaETier(de) {
  if (de < 2)   return "close";        // virtually identical
  if (de < 5)   return "acceptable";   // good hobby match
  if (de < 10)  return "loose";        // visibly different but related
  return "far";                        // distant — best we have, but not close
}

// LAB hue-tilt helper used by the ladder. Tilting the hue by a fixed angle
// (in degrees) lets the user pick a non-arbitrary direction for shadow shift:
//   "warm" → tilt toward red (yellow→orange→brown, red→darker red, blue→purple)
//   "cool" → tilt toward green-blue (yellow→olive, red→magenta, etc.)
//   "neutral" → no tilt, pure value shift
// We skip tilting when the base is near-grey (low chroma) — there's no hue to rotate.
function shiftLab(lab, dL, hueTiltDeg) {
  let [L, a, b] = lab;
  L = L + dL;
  if (hueTiltDeg) {
    const C = Math.hypot(a, b);
    if (C > 2) {
      const h = Math.atan2(b, a);
      const newH = h + hueTiltDeg * Math.PI / 180;
      a = C * Math.cos(newH);
      b = C * Math.sin(newH);
    }
  }
  return [L, a, b];
}

const SHADOW_HUE_TILT = { neutral: 0, warm: -25, cool: +25 };  // degrees

// LAB → sRGB hex (D65). Inverse of the conversion used at build time.
function labToHex(L, a, b) {
  const fy = (L + 16) / 116;
  const fx = a / 500 + fy;
  const fz = fy - b / 200;
  const unf = t => (t > 0.206897 ? t * t * t : (t - 16 / 116) / 7.787);
  const X = 0.95047 * unf(fx), Y = 1.0 * unf(fy), Z = 1.08883 * unf(fz);
  let r =  3.2404542 * X + -1.5371385 * Y + -0.4985314 * Z;
  let g = -0.9692660 * X +  1.8760108 * Y +  0.0415560 * Z;
  let bl=  0.0556434 * X + -0.2040259 * Y +  1.0572252 * Z;
  const gam = v => (v <= 0.0031308 ? 12.92 * v : 1.055 * Math.pow(v, 1 / 2.4) - 0.055);
  const clamp = v => Math.max(0, Math.min(1, gam(v)));
  const hex = n => Math.round(n * 255).toString(16).padStart(2, "0").toUpperCase();
  return "#" + hex(clamp(r)) + hex(clamp(g)) + hex(clamp(bl));
}

// sRGB hex → LAB (D65). Inverse of labToHex — used to convert authored deck
// colours and user-picked colour-input values into LAB so they can be matched
// against the paint catalogue via deltaE2000. The build-time pipeline produces
// LAB from sRGB the same way; keeping the two consistent matters because deck
// matches are computed at page-load and any rounding drift would shift ΔE pills.
function hexToLab(hex) {
  const h = hex.replace("#", "");
  const r = parseInt(h.slice(0, 2), 16) / 255;
  const g = parseInt(h.slice(2, 4), 16) / 255;
  const b = parseInt(h.slice(4, 6), 16) / 255;
  const lin = v => v <= 0.04045 ? v / 12.92 : Math.pow((v + 0.055) / 1.055, 2.4);
  const R = lin(r), G = lin(g), B = lin(b);
  const X = (0.4124564 * R + 0.3575761 * G + 0.1804375 * B) / 0.95047;
  const Y = (0.2126729 * R + 0.7151522 * G + 0.0721750 * B) / 1.00000;
  const Z = (0.0193339 * R + 0.1191920 * G + 0.9503041 * B) / 1.08883;
  const f = t => t > 0.008856 ? Math.cbrt(t) : (7.787 * t + 16 / 116);
  const fx = f(X), fy = f(Y), fz = f(Z);
  return [116 * fy - 16, 500 * (fx - fy), 200 * (fy - fz)];
}

// Find the best 2-paint mix from a given range that approximates targetLab.
// Linear LAB interpolation is a hobby-grade approximation of paint mixing
// (real mixing is subtractive, but at small ratios it's close enough). We
// reject mixes where the optimal ratio is near 0 or 1 — that just means
// "use one of the two paints", not really a mix.
function findMixRecipe(targetLab, range, opts = {}) {
  const minRatio = opts.minRatio ?? 0.15;
  const limit    = opts.limit ?? 3;
  // Type rules
  //   - same-type mixes ALWAYS allowed and unconstrained (within minRatio)
  //   - cross-type mixes allowed only if the companion type is listed
  //     (e.g. metallic shadows can carry a small ink/wash companion)
  //   - cross-type mixes are clamped so the base type stays MAJORITY
  //     (real painters glaze a metallic with a small amount of wash, not 50/50)
  const baseType = opts.baseType || null;
  const companionTypes = opts.companionTypes
    ? new Set(opts.companionTypes)
    : null;
  const minorityCap = opts.minorityCap ?? 0.30;
  // Allowed ingredient types = baseType (always) + companion types (optional)
  const allowedTypes = baseType
    ? new Set([baseType, ...(companionTypes || [])])
    : null;
  const candidates = ALL_PAINTS.filter(p =>
    p.range === range && (!allowedTypes || allowedTypes.has(p.type)));
  if (candidates.length < 2) return [];
  const out = [];
  for (let i = 0; i < candidates.length; i++) {
    for (let j = i + 1; j < candidates.length; j++) {
      const A = candidates[i], B = candidates[j];
      const dx = A.lab[0] - B.lab[0];
      const dy = A.lab[1] - B.lab[1];
      const dz = A.lab[2] - B.lab[2];
      const tx = targetLab[0] - B.lab[0];
      const ty = targetLab[1] - B.lab[1];
      const tz = targetLab[2] - B.lab[2];
      // Require at least ONE ingredient to be of the base type. Two pure
      // companions (e.g. ink+ink when the base is metallic) is not a valid
      // mix — the metallic must be present.
      if (baseType) {
        const Aisbase = A.type === baseType;
        const Bisbase = B.type === baseType;
        if (!Aisbase && !Bisbase) continue;
      }

      const denom = dx * dx + dy * dy + dz * dz;
      if (denom < 0.5) continue; // A and B virtually identical → no useful mix
      let r = (tx * dx + ty * dy + tz * dz) / denom;
      r = Math.max(0, Math.min(1, r));

      // Cross-type clamp: the base-type ingredient must stay MAJORITY when
      // mixing with a companion (physical realism — a metallic glazed with a
      // small amount of wash, not the other way around).
      if (baseType && A.type !== B.type) {
        const Aisbase = A.type === baseType;
        if (Aisbase) {
          if (r < 1 - minorityCap) r = 1 - minorityCap;
        } else {
          if (r > minorityCap) r = minorityCap;
        }
      }

      if (r < minRatio || r > 1 - minRatio) continue;
      const mixLab = [
        r * A.lab[0] + (1 - r) * B.lab[0],
        r * A.lab[1] + (1 - r) * B.lab[1],
        r * A.lab[2] + (1 - r) * B.lab[2],
      ];
      const de = deltaE2000(mixLab, targetLab);
      out.push({
        A, B, ratioA: r, deltaE: de, mixLab,
        mixHex: labToHex(mixLab[0], mixLab[1], mixLab[2]),
        crossType: A.type !== B.type,
      });
    }
  }
  out.sort((x, y) => x.deltaE - y.deltaE);
  return out.slice(0, limit);
}

// Find the closest paint to targetLab in active brands, optionally excluding a range.
function nearestCrossRange(targetLab, excludeRange, opts = {}) {
  return nearestForLab(targetLab, {
    minL: opts.minL,
    maxL: opts.maxL,
    excludeIds: opts.excludeIds,
    // restrictToActiveBrands defaults true; restrictRange unset → search across all brands
  });
}

function nearestForLab(lab, opts = {}) {
  const excludeIds = new Set();
  if (opts.excludeId) excludeIds.add(opts.excludeId);
  if (opts.excludeIds) for (const id of opts.excludeIds) excludeIds.add(id);
  const restrictRange = opts.restrictRange || null;
  const restrictToActiveBrands = opts.restrictToActiveBrands !== false;
  // Optional L (lightness) window — used by the ladder to enforce monotonic ordering.
  const minL = opts.minL ?? -Infinity;
  const maxL = opts.maxL ??  Infinity;
  // Optional type-exclusion — used by the deck so a hue-driven palette swatch
  // never gets matched to a metallic paint (LAB can't represent flake/shimmer,
  // so a "gold" swatch would otherwise tie with a flat yellow). Pass e.g.
  // excludeTypes: ["metallic"] to keep candidates honest.
  const excludeTypes = opts.excludeTypes ? new Set(opts.excludeTypes) : null;
  let bestDe = Infinity, bestPaint = null;
  for (const p of ALL_PAINTS) {
    if (restrictRange && p.range !== restrictRange) continue;
    if (!restrictRange && restrictToActiveBrands && !state.brands.has(p.brand)) continue;
    if (excludeIds.has(p.id)) continue;
    if (excludeTypes && excludeTypes.has(p.type)) continue;
    if (p.lab[0] < minL || p.lab[0] > maxL) continue;
    const de = deltaE2000(lab, p.lab);
    if (de < bestDe) { bestDe = de; bestPaint = p; }
  }
  return bestPaint ? { paint: bestPaint, de: bestDe } : null;
}

// When the rung target hit the L floor/ceiling (deep shadow or extreme
// highlight at high contrast), ΔE inflates because pure black has C=0 while
// the target carries the base paint's chroma. In painter terms, the darkest
// (or lightest) paint that satisfies the L constraint IS the right answer —
// black sells the deep shadow even if the hue doesn't match exactly. This
// helper returns the most extreme paint in the given pool.
function findExtremeForLab(targetLab, opts, direction) {
  const excludeIds = new Set();
  if (opts.excludeId) excludeIds.add(opts.excludeId);
  if (opts.excludeIds) for (const id of opts.excludeIds) excludeIds.add(id);
  const restrictRange = opts.restrictRange || null;
  const restrictToActiveBrands = opts.restrictToActiveBrands !== false;
  const minL = opts.minL ?? -Infinity;
  const maxL = opts.maxL ??  Infinity;
  const candidates = [];
  for (const p of ALL_PAINTS) {
    if (restrictRange && p.range !== restrictRange) continue;
    if (!restrictRange && restrictToActiveBrands && !state.brands.has(p.brand)) continue;
    if (excludeIds.has(p.id)) continue;
    if (p.lab[0] < minL || p.lab[0] > maxL) continue;
    candidates.push(p);
  }
  if (!candidates.length) return null;
  candidates.sort((a, b) => direction === "darkest"
    ? a.lab[0] - b.lab[0]
    : b.lab[0] - a.lab[0]);
  const paint = candidates[0];
  return { paint, de: deltaE2000(targetLab, paint.lab) };
}

// ============================================================
// DOM helpers
// ============================================================
function el(tag, attrs = {}, ...children) {
  const n = document.createElement(tag);
  for (const [k, v] of Object.entries(attrs)) {
    if (k === "class") n.className = v;
    else if (k.startsWith("on")) n.addEventListener(k.slice(2), v);
    else if (v === true) n.setAttribute(k, "");
    else if (v !== false && v != null) n.setAttribute(k, v);
  }
  for (const c of children) {
    if (c == null || c === false) continue;
    n.append(c.nodeType ? c : document.createTextNode(c));
  }
  return n;
}

function pickLabelColor(hex) {
  const r = parseInt(hex.slice(1,3),16), g = parseInt(hex.slice(3,5),16), b = parseInt(hex.slice(5,7),16);
  const yiq = (r*299 + g*587 + b*114) / 1000;
  return yiq >= 140 ? "rgba(0,0,0,0.75)" : "rgba(255,255,255,0.9)";
}

function paintRow(paint, opts = {}) {
  const { de = null, onClick = null, actionLabel = null, onAction = null } = opts;
  const row = el("div", { class: "paint-row" });
  if (onClick) row.style.cursor = "pointer";
  row.append(el("span", { class: "swatch", style: `background:${paint.rgb}` }));
  const meta = el("div");
  meta.append(el("div", { class: "paint-name" }, paint.name));
  const sub = paint.code ? `${paint.range} · ${paint.code}` : paint.range;
  meta.append(el("div", { class: "paint-meta" }, `${paint.rgb}  ·  ${sub}`));
  row.append(meta);
  if (de != null) {
    row.append(el("span", { class: "delta " + deltaETier(de) }, "ΔE " + de.toFixed(1)));
  }
  if (actionLabel) {
    const b = el("button", {}, actionLabel);
    b.addEventListener("click", e => { e.stopPropagation(); onAction && onAction(paint); });
    b.style.marginLeft = "auto";
    row.append(b);
  }
  if (onClick) row.addEventListener("click", () => onClick(paint));
  return row;
}

function paintTile(p, opts = {}) {
  const { onClick = null } = opts;
  const tile = el("div", { class: "tile", style: `background:${p.rgb}`, title: `${p.name} — ${p.range} — ${p.rgb}` });
  const labelColor = pickLabelColor(p.rgb);
  if (p.code) tile.append(el("div", { class: "tile-code", style: `color:${labelColor}` }, p.code));
  const foot = el("div", { class: "tile-foot" });
  foot.append(el("div", { class: "tile-brand" }, p.range));
  foot.append(el("div", { class: "tile-name" }, p.name));
  tile.append(foot);
  if (onClick) tile.addEventListener("click", () => onClick(p));
  return tile;
}

// ============================================================
// Shared UI: brand filter, threshold slider, palette summary, nav
// ============================================================
function renderBrandFilter(containerId = "brandFilter") {
  const bar = document.getElementById(containerId);
  if (!bar) return;
  bar.innerHTML = "";
  bar.append(el("span", { class: "label" }, "brands:"));
  for (const b of BRANDS) {
    const active = state.brands.has(b);
    const chip = el("label", { class: "chip" + (active ? " active" : "") });
    chip.append(el("input", { type: "checkbox", checked: active }));
    chip.append(document.createTextNode(b));
    chip.addEventListener("click", e => {
      e.preventDefault();
      if (state.brands.has(b)) state.brands.delete(b);
      else state.brands.add(b);
      if (state.brands.size === 0) state.brands.add(b);
      saveState();
      renderBrandFilter(containerId);
      fireBrandsOrThreshold();
    });
    bar.append(chip);
  }
}

function wireThresholdSlider(sliderId = "thresholdSlider", valueId = "thresholdValue") {
  const slider = document.getElementById(sliderId);
  const valEl = document.getElementById(valueId);
  if (!slider) return;
  slider.value = state.threshold;
  if (valEl) valEl.textContent = state.threshold.toFixed(1);
  slider.addEventListener("input", e => {
    state.threshold = +e.target.value;
    if (valEl) valEl.textContent = state.threshold.toFixed(1);
    saveState();
    fireBrandsOrThreshold();
  });
}

function renderSelectionSummary(containerId = "selectionSummary") {
  const box = document.getElementById(containerId);
  if (!box) return;
  box.innerHTML = "";
  if (!state.selectedPaintId) {
    box.append(el("span", { class: "paint-meta" }, "no paint selected"));
    return;
  }
  const p = byId.get(state.selectedPaintId);
  if (!p) return;
  box.append(el("span", { class: "swatch swatch-lg", style: `background:${p.rgb}` }));
  const meta = el("div");
  meta.append(el("div", { class: "paint-name" }, p.name));
  const sub = p.code ? `${p.range} · ${p.code}` : p.range;
  meta.append(el("div", { class: "paint-meta" }, sub));
  box.append(meta);
}

function renderNav(activeId) {
  const nav = document.getElementById("siteNav");
  if (!nav) return;
  const links = [
    { id: "studio",  href: "index.html",   label: "Pick & compare" },
    { id: "deck",    href: "deck.html",    label: "Deck of palettes" },
    { id: "browse",  href: "browse.html",  label: "Browse ranges" },
    { id: "recipes", href: "recipes.html", label: "Recipes" },
  ];
  nav.innerHTML = "";
  for (const l of links) {
    const a = el("a", { href: l.href }, l.label);
    if (l.id === activeId) a.classList.add("active");
    nav.append(a);
  }
}

// ============================================================
// Recipes — user-saved painting schemes (photo + steps).
// Stored under its own localStorage key because the image data URLs are bulky
// and we don't want them migrating with the main app state.
// ============================================================
const RECIPES_KEY = "myminipaint.recipes.v1";

function loadRecipes() {
  try {
    const raw = localStorage.getItem(RECIPES_KEY);
    return raw ? JSON.parse(raw) : [];
  } catch { return []; }
}
function saveRecipes(recipes) {
  localStorage.setItem(RECIPES_KEY, JSON.stringify(recipes));
}
function newRecipeId() {
  return "r_" + Date.now().toString(36) + Math.random().toString(36).slice(2, 6);
}

// Step-text vocabulary that's commonly used in painting recipes — when one of
// these capitalised words appears immediately before a single-word paint match,
// it's just a verb/header, not part of a compound paint name.
const PAINT_STEP_VERBS = new Set([
  "use", "mix", "apply", "add", "drop", "drybrush", "wet", "dry",
  "base", "basecoat", "layer", "shade", "shadow", "highlight", "edge",
  "final", "first", "next", "then", "now", "last", "second", "third",
  "paint", "stipple", "feather", "glaze", "wash", "ink", "thin",
  "with", "into", "over", "and", "or", "the", "a", "an",
  "step", "recess", "raised", "areas",
]);

// Try to find paints mentioned in a free-text step. Honours word boundaries,
// prefers longer names first ("Anthracite Grey" beats "Grey"). For SINGLE-word
// paint matches, refuses to chop a capitalised compound — "Rubber Black"
// where Rubber Black isn't in our DB stays as plain text instead of silently
// linking to "Black". MULTI-word matches are always accepted regardless of the
// preceding word (the multi-word match is already specific enough).
function findPaintsInStepText(text) {
  if (!text) return [];
  const norm = text.toLowerCase();
  const candidates = [...new Set(ALL_PAINTS.map(p => p.name))]
    .sort((a, b) => b.length - a.length);
  const out = [];
  const taken = [];
  const isWordChar = ch => /[a-zA-Z0-9]/.test(ch || "");
  for (const name of candidates) {
    const isSingleWord = !name.includes(" ");
    const lower = name.toLowerCase();
    let from = 0;
    while (from < norm.length) {
      const idx = norm.indexOf(lower, from);
      if (idx < 0) break;
      const end = idx + name.length;
      const before = idx > 0 ? text[idx - 1] : "";
      const after  = end < text.length ? text[end] : "";
      if (isWordChar(before) || isWordChar(after)) { from = idx + 1; continue; }
      // Case discipline: paints in step text are conventionally written with
      // an initial capital letter. Lowercase mentions ("dirt and mud") are
      // almost always referring to real-world things, not the paint.
      if (text[idx] !== name[0]) { from = idx + 1; continue; }
      // Compound-name guard, single-word matches only.
      if (isSingleWord) {
        const prevToken = text.slice(0, idx).trimEnd().match(/([A-Za-z]+)\s*$/);
        if (prevToken && /^[A-Z]/.test(prevToken[1]) &&
            !PAINT_STEP_VERBS.has(prevToken[1].toLowerCase())) {
          from = idx + 1; continue;
        }
        const nextToken = text.slice(end).trimStart().match(/^([A-Za-z]+)/);
        if (nextToken && /^[A-Z]/.test(nextToken[1]) &&
            !PAINT_STEP_VERBS.has(nextToken[1].toLowerCase())) {
          from = idx + 1; continue;
        }
      }
      if (taken.some(([s, e]) => !(end <= s || idx >= e))) { from = idx + 1; continue; }
      taken.push([idx, end]);
      const paint = ALL_PAINTS.find(p => p.name === name);
      if (paint) out.push({ paint, position: idx });
      from = end;
    }
  }
  out.sort((a, b) => a.position - b.position);
  return out;
}

// ============================================================
// Selection
// ============================================================
function setSelected(paint) {
  state.selectedPaintId = paint ? paint.id : null;
  state.compareWithId = null;
  saveState();
  fireSelection();
}
function clearSelected() { setSelected(null); }
function setCompareWith(paint) {
  state.compareWithId = paint ? paint.id : null;
  saveState();
  fireSelection();
}
function swapCompare() {
  if (!state.compareWithId || !state.selectedPaintId) return;
  [state.selectedPaintId, state.compareWithId] = [state.compareWithId, state.selectedPaintId];
  saveState();
  fireSelection();
}

// ============================================================
// Deck — saved palette objects.
// A "palette" is { id, title, theme, swatches: [{ name, hex }, ...] }. Each
// swatch is just a colour; the live paint match (brand-bound) is computed at
// render time so the same palette adapts to whichever brands the user has
// enabled. Stored under its own localStorage key (separate from recipes — the
// shape is different and palettes carry no image data, so the size profile is
// tiny enough to want its own namespace).
// ============================================================
const PALETTES_KEY = "myminipaint.palettes.v1";

function loadPalettes() {
  try {
    const raw = localStorage.getItem(PALETTES_KEY);
    return raw ? JSON.parse(raw) : [];
  } catch { return []; }
}
function savePalettes(palettes) {
  localStorage.setItem(PALETTES_KEY, JSON.stringify(palettes));
}
function newPaletteId() {
  return "pal_" + Date.now().toString(36) + Math.random().toString(36).slice(2, 6);
}

// For each swatch in the palette, find the closest paint in active brands.
// Returns one entry per swatch (matched paint can be null if no brands enabled).
// Metallics are excluded from match candidates: LAB has no concept of metallic
// flake, so a "gold" hex would otherwise tie with a flat yellow base — the
// painter ends up with a misleading suggestion. The deck is a HUE scheme; the
// painter chooses metallic vs non-metallic finish separately.
function matchPaletteToActiveBrands(palette) {
  return palette.swatches.map(sw => {
    const lab = hexToLab(sw.hex);
    const hit = nearestForLab(lab, { excludeTypes: ["metallic"] });
    return { swatch: sw, lab, hit };
  });
}
