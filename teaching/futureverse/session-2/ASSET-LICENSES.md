# Asset & license audit — session-2.qmd ("mirai, mori & mizu: async and shared memory")

Audit date: 2026-12-09. Scope: every vendored/bundled library and artwork used by
`teaching/futureverse/session-2/session-2.qmd` and its shared dependencies
(`_extensions/astdeck/`, `images/lmjl.jpg`, theme SCSS).
Verdicts assume the deck is published openly on GitHub Pages (redistribution of
page assets). MD5 hashes are given so the vendored copies can be re-verified
against upstream.

---

## 1. Artwork in `teaching/futureverse/session-2/images/`

### 1a. Original deck artwork — OK to embed as-is

| Path | What it is | License | Provenance |
|---|---|---|---|
| `images/dispatcher.svg` | Animated SMIL comparison of `plan(multisession)` socket-per-worker vs mirai dispatcher thread | Original work, no third-party elements | Created for this deck; git log `6c10fa7` / `910fb5a` "session-2: dispatcher slide…". Comments inside the file name each panel; no `<image>`, `<text>`-embedded fonts, external hrefs, or copied markers |
| `images/nanonext-stack.svg` | Packet-trip diagram host → nanonext → NNG → daemon | Original work | git log `94f1061` "session-2: nanonext stack animation…" |
| `images/copy-panic.svg` | 200 MB object copied to 8 workers, RAM meter fills to 1.6 GB | Original work | git log `04f2e01` "session-2: animated copy-fan…" |
| `images/share-once.svg` | Without/with mori: 8 copies vs one shared 200 MB segment | Original work | git log `3b5ebfd` "session-2: share-once animation…" |

All four are hand-drawn SVG (markers, rects, SMIL `<animateMotion>` paths) with
role/aria labels; nothing is traced or copied from third parties. No embedded
fonts or raster images (grep for `<image|font-family|href=` finds none).

### 1b. Hex logos — OK with attribution (official package artwork, vendored verbatim)

| Path | What it is | License | Provenance |
|---|---|---|---|
| `images/hex-mirai.svg` | Official mirai hex logo | Package files MIT (+ file LICENSE) — see below | **Byte-identical copy of `man/figures/logo.svg` in `r-lib/mirai` (MD5 `bbeb74905abf62f87c9dbe22b688775d`)** |
| `images/hex-mori.svg` | Official mori hex logo | Same | **Byte-identical copy of `man/figures/logo.svg` in `r-lib/mori` (MD5 `61c0d1c6a36b7c31a0ec933d64071a70`)** |
| `images/hex-mizu.svg` | Official mizu hex logo | Same | **Byte-identical copy of `man/figures/logo.svg` in `shikokuchuo/mizu` (MD5 `b398bc9160cdcf97ba6d5826f917f279`)** |

Key findings:

- The three deck SVGs are **not hand-built originals and not traces**: they are
  byte-for-byte the packages' published logos (verified by MD5 against the
  `main` branches of `r-lib/mirai`, `r-lib/mori`, `shikokuchuo/mizu`).
- Packages are **MIT + file LICENSE** (DESCRIPTION `License:` fields, retrieved
  2026-12-09 from all three repos). The logos live under `man/figures/`, i.e.
  inside the MIT-licensed package sources; no separate artwork license exists.
- **Designer**: no external designer is credited anywhere (READMEs, NEWS,
  `_pkgdown.yml`, CREDITS). The logos were added by the package author himself:
  git history shows PRs **shikokuchuo/mori#46** ("Add mori hex logo",
  author/committer `shikokuchuo` = Charlie Gao) and **r-lib/mirai#622**
  ("Update mirai hex logo", author `shikokuchuo`). A non-minified source of the
  mirai logo exists in `dev/images/mirai.svg` (uncredited, same author). So the
  traceable designer is **Charlie Gao (shikokuchuo)**; the logos are effectively
  authored by the package maintainer and shipped under the package MIT terms.
- No embedded fonts or raster images inside the SVGs (only vector paths), so no
  secondary licensing is triggered.
- Verdict: **OK with attribution.** Re-embedding + minification is MIT-permitted,
  but the MIT terms ask that the copyright notice travel with substantial
  portions. Recommended: add one attribution line near the slide-2.x hex trio
  (e.g., "mirai / mori / mizu hex logos © package authors (Charlie Gao) —
  [repos], MIT") and note the provenance in this file.

---

## 2. `_extensions/emilhvitfeldt/` — Quarto extensions

All EmilHvitfeldt extensions below were installed via `quarto add` (standard
Quarto extension mechanism) at the versions pinned in their `_extension.yml`
files. Per-file integrity was checked by downloading the tagged upstream files
and MD5-comparing.

> **Update (2026-12-09):** the deck only ever uses **codewindow** (the sole
> entry under `revealjs-plugins`). `arrows`, `roughnotation`, and `zoom-vp`
> were wired as `filters` but never invoked in the deck body, so they were
> removed (commit `acb3400` — `git rm _extensions/emilhvitfeldt/{arrows,
> roughnotation,zoom-vp}` and dropped from `session-2.qmd`). Sections 2a/2c/2d
> are kept below for provenance; the only vendored EmilHvitfeldt extension
> remaining is codewindow (§2b).

### 2a. `roughnotation/` (version 2.1.0) — REMOVED 2026-12-09, for provenance only

Files: `_extension.yml`, `_schema.yml`, `_snippets.json`, `rough.lua`,
`rough.js`, `flourish-bridge.js`, `rough.css`, `assets/rough-notation.iife.js`.

- Upstream: `EmilHvitfeldt/quarto-roughnotation`. Files match tag **v2.1.0**
  exactly: `rough-notation.iife.js` MD5 `a735368c17e21b93e57114545eb0edeb`,
  `rough.js` `24db2c7eaa3a81258b88c5169e2006e8`, `flourish-bridge.js`
  `320b100ae4fa2f54f9103ab523b73dbf`, `rough.lua`, `_schema.yml`, `_snippets.json`
  all identical to tag v2.1.0.
- `rough-notation.iife.js` is the **RoughNotation library** (github
  `rough-stuff/rough-notation`), **MIT © 2020 Preet Shihn** (license fetched
  from the upstream repo). The iife is a build of that library, with a small
  patch already applied upstream by the extension author (see extension NEWS:
  v2.2.0 fixed an undraw snap; our copy is the pre-2.2.0 v2.1.0 bundle).
- ⚠ **Red flag A** (historical): the extension repo `EmilHvitfeldt/quarto-roughnotation` has
  **no LICENSE file** (checked root listing; README/NEWS/DEV.md mention no
  license). GitHub's default is all-rights-reserved; there is no explicit grant
  for the extension's own code (lua/js glue). Publishing it via `quarto add`
  signals intent to distribute, but that is not a license.
- ⚠ **Red flag B** (historical): the vendored `rough-notation.iife.js` carried
  **no embedded MIT notice** (grep for `MIT|Preet` finds nothing). MIT requires
  the notice in copies/substantial portions; the notice is currently preserved
  only upstream. Both flags are now moot — the extension is no longer shipped.

### 2b. `codewindow/` (version 1.6.0) — OK to embed as-is (MIT, LICENSE vendored); one local patch

Files: `_extension.yml` (v1.6.0), `codewindow.css`, `codewindow.js`, `LICENSE`
(MIT, © 2023–2026 Emil Hvitfeldt — byte-identical to upstream `main`,
vendored 2026-12-14).

- Upstream: `EmilHvitfeldt/quarto-revealjs-codewindow`.
  - `codewindow.css` MD5 `17ff6170c8e14c2c5abdede7a542d912` — **identical to tag
    v1.6.0**.
  - `codewindow.js`: identical to v1.6.0 **plus one documented local patch**
    (~18 lines, `codewindow.js` lines 272–289): a fragment-ordering fix that
    strips `data-fragment-index` from non-trigger siblings so the
    `cw-fragment-trigger` spans sort before a trailing takeaway fragment. The
    patch is commented in the file and matches the deck's own scripting style —
    a local derivative, not upstream.
- ✅ **License: MIT (retroactive)** — upstream repo
  `EmilHvitfeldt/quarto-revealjs-codewindow` now carries a LICENSE file
  (`MIT License, Copyright (c) 2023-2026 Emil Hvitfeldt`; repo spdx `MIT`),
  and the upstream README states MIT "applies to all versions of the
  extension, including releases made before the license file was added" — so
  the grant covers our vendored v1.6.0. Verified 2026-12-14; the earlier
  red flag (no LICENSE) is **cleared**.
- ✅ **Not licensed by `mcanouil/quarto-code-window`** (that repo is a
  *different*, lua-based code-window extension — `_extensions/code-window/`,
  author Mickaël Canouil, MIT) — irrelevant now that upstream's own MIT
  covers this copy; recorded for provenance. Migration to mcanouil's extension
  was evaluated and is **not a drop-in** (see AUDIT report "Licensing note").
- **Notice-in-copies note (resolved)**: MIT asks that the copyright notice
  travel with copies / substantial portions. The vendors' copy of the upstream
  LICENSE now ships inside the codewindow dir (`LICENSE` added 2026-12-14,
  byte-identical to upstream `main`), so the notice travels with the copy;
  this file and the astdeck README carry the attribution as well.
- Note: `codewindow.js` embeds inline SVG icons for Sass and Git logos
  (`svg_sass`, `svg_git` constants, lines 23 & 67). These are trademarked brand
  glyphs rendered as monochrome path data inside the plugin; they are present in
  the unmodified upstream file (upstream v1.6.0 contains the same icons), used
  here only in slide mockups mimicking those tools' UIs. Upstream README
  attributes its file icons to Simple Icons (CC0); the SVG path data here
  predates that note and carries no separate artwork license — treat as
  decorative UI chrome of the code-window plugin (same status as upstream).
  Flagged for awareness, see §4.

### 2c. `zoom-vp/` (version 0.2.0) — REMOVED 2026-12-09, for provenance only

Files: `_extension.yml` (0.2.0), `_schema.yml`, `_snippets.json`, `zoom-vp.js`,
`zoom-vp.lua`.

- Upstream: `EmilHvitfeldt/quarto-revealjs-zoom` (repo found by searching
  "Zoom Viewpoint"; the extension directory is `_extensions/zoom-vp/`).
  `zoom-vp.js` MD5 `6f3a09ec85160a0c6ac350ff0cf4a8ba` and `zoom-vp.lua`
  `8af0dcd4e1d59f248c7ac91091af257a` — **identical to upstream `main`**
  (version 0.2.0 matches the yml).
- ⚠ **Red flag**: upstream repo has **no LICENSE file**.
- The zoom math is original to the extension (implements van Wijk & Nuij's
  2003 zooming model, per header comment); not a copy of d3-zoom code.

### 2d. `arrows/` (version 0.2.0) — REMOVED 2026-12-09, for provenance only

Files: `_extension.yml` (0.2.0), `_schema.yml`, `_snippets.json`, `arrows.lua`,
`utils.lua`.

- Upstream: `EmilHvitfeldt/quarto-arrows`. `arrows.lua` MD5
  `5825a4e70f2a9acd4e8592d4a3f43d24` — **identical to tag v0.2.0**; `utils.lua`
  `f273966e5e2dc920e6f296d1b2d7abef` — identical to `main`.
- ⚠ **Red flag**: upstream repo has **no LICENSE file**.

---

## 3. `_extensions/mcanouil/tabset/` (version 1.4.2) — OK to embed as-is (MIT)

Files: `_extension.yml` (1.4.2), `_schema.yml`, `_snippets.json`, `tabset.js`,
`LICENSE`.

- Upstream: `mcanouil/quarto-revealjs-tabset`. Repo license: **MIT**; the
  vendored `LICENSE` is the full MIT text **© 2026 Mickaël Canouil** (matches
  upstream LICENSE file).
- `tabset.js` MD5 `3be7b8b182ccd96e48989b4e57311193` — **identical to upstream
  tag `1.4.2`** (verified against the tag, which matches the yml version).
- `tabset.js` header: `@license MIT @copyright 2026 Mickaël Canouil`.
- Verdict: clean. MIT permits redistribution/minification with notice; the
  notice is present in both `LICENSE` and the JS header.

---

## 4. `images/lmjl.jpg` — site-owner's own logo (site root) — OK to embed as-is

- Deck front matter: `logo: /images/lmjl.jpg` (session-2.qmd line 6).
- File metadata: JPEG 906×905, created/edited with GIMP 2.8.18 in June 2018 —
  consistent with the owner's own artwork.
- Git provenance: commit `1a7a78c` "Added LMJL logo" by **Aymeric Stamm**
  (2020-12-15), carried through `f813b84` "Switch to distill…" into the site.
  LMJL is the owner's lab/identity (CNRS). → personal artwork, no third-party
  claim. Original PNG counterpart (`images/logo-lmjl.png`) referenced from
  `_brand.yml`.
- The logo appears as the deck masthead; the `logo-link.html` slidecrafting
  script (an original helper, see §5) wraps it in a link back to the course
  homepage.

---

## 5. `_extensions/astdeck/` — original in-repo helper scripts — OK to embed as-is

Files used by this deck via the `astdeck-revealjs` extension
(`format: astdeck-revealjs` in session-2.qmd):
`spread-script.html`, `mono-whitespace.html`, `logo-link.html`,
`paper-adv-popup.html`, `styles_template.scss`, `code-pop.lua` (plus the sim
scripts bundled in the extension's `include-after-body:`).

- Every file carries explanatory header comments in the deck author's own voice
  describing deck-specific behaviors (e.g. `mono-whitespace.html` "Make the
  'spaces at the end of code lines' visible in the code-pop popup card…",
  `code-pop.lua` "RevealJS filter for Quarto: appends a code-pop trigger to
  every content slide", `logo-link.html` "Make the CNRS logo … link back to the
  course website homepage").
- Git history (`git log --diff-filter=A`) shows them authored in-repo across the
  teaching sessions (e.g. `5caf0a6`, `ad6db96`, `d7342fd`), not copied in.
- Grep for third-party/attribution markers (`copyright|license|©|stackoverflow|
  w3schools|mdn|tutorial…`) across `_extensions/astdeck/` finds none.
- Simulators (`queue-sim.html`, `sim-async.html`, `sim-chunk.html`,
  `sim-cli.html`, `sim-progress.html`) are likewise original per-file
  JavaScript simulation widgets written for specific slides (10.2, 8.3, etc.).
- Verdict: all original; no attribution obligations.

---

## 6. Environment / framework assets

- **reveal.js, Quarto-distributed JS/CSS**: the deck renders with Quarto's
  default `revealjs` format, which bundles reveal.js and dependencies from the
  Quarto release itself. Quarto is MIT (with some GPL-licensed bundled
  components); reveal.js is MIT. Per the task's scope note, assets shipped as
  part of the Quarto distribution are covered by Quarto's licensing — no
  separate audit performed. No local `reveal.js` vendored copy exists in this
  repo (checked: nothing under `_extensions/` or `resources/` vendors reveal.js).
- **Theme SCSS** (`_extensions/astdeck/styles_template.scss`,
  `_extensions/astdeck/astamm-theme.scss`, `_brand.yml`): original styling; no
  copied CSS blocks detected.
- **Fonts**: `_brand.yml` loads **Jura from Google Fonts** at *render/runtime*
  (`typography.fonts.source: google`); `astamm-theme.scss` references Jura /
  JetBrains Mono / monospace by family name only. **No font files are vendored**
  in the repo (`find -iname "*jura*"` etc. finds none). Jura is SIL OFL 1.1 (on
  Google Fonts), referenced by URL, not bundled — no embedding restriction is
  triggered. JetBrains Mono falls back to whatever the viewer's system
  provides; no TTF/OTF is shipped.

---

## 7. Red flags & items needing your sign-off

1. **`codewindow` license — RESOLVED (MIT, retroactive)** — upstream
   `quarto-revealjs-codewindow` now carries a LICENSE (`MIT License,
   Copyright (c) 2023-2026 Emil Hvitfeldt`; repo spdx `MIT`), and the README
   states MIT applies to all versions including pre-LICENSE releases — so
   v1.6.0 here is covered (verified 2026-12-14). The earlier
   all-rights-reserved concern is cleared; see §2b. ⚠ 2026-12-14: confirmed
   `mcanouil/quarto-code-window` (MIT) is a *different* extension and does not
   license this vendored copy, and migration is not drop-in (no per-block
   width, no fragment tabs, revealjs not listed). **Accepted (unchanged)**:
   keep as-is, standard `quarto add` use. Remaining note: MIT's
   notice-in-copies — **resolved** 2026-12-14 by vendoring the upstream
   LICENSE into the codewindow dir (§2b); this file and the astdeck README
   carry the attribution as well.
2. **Missing MIT notice on vendored `rough-notation.iife.js`** — Moot: the
   extension is removed (commit `acb3400`), so the bundle is no longer shipped.
   (Historical note: the underlying RoughNotation library is MIT © 2020 Preet
   Shihn; if the extension is ever reinstated, preserve the notice in-repo.)
3. **`codewindow.js` is a locally patched derivative** (fragment-ordering fix,
   lines 272–289) of an **MIT** upstream — the patch is fine in itself (MIT
   permits derivatives with the notice), it does not enlarge any licensing
   question now that item 1 is resolved, and if the extension is ever replaced,
   the patch must be re-applied by hand.
4. **Hex logos: attribution, not permission, is the open question** — MIT
   package terms cover the artwork (it lives in the packages' `man/figures/`),
   so embedding is permitted; the MIT notice is not currently reproduced next
   to the logos. Designer: **Charlie Gao (shikokuchuo)**, the package author —
   added via his own PRs (mori #46, mirai #622); no external designer credited
   in any upstream source. Recommend a caption/attribution on the slide.
5. **Inline Sass/Git brand icons in `codewindow.js`** (lines 23, 67) — bundled
   inside the now-MIT plugin. Present unmodified in upstream; usage here is
   decorative slide chrome (mimicking RStudio/git UIs) and identical to what
   the extension's users all over the web ship. Upstream README attributes its
   file icons to Simple Icons (CC0), but these two path constants predate that
   note and carry no separate artwork license; flagging so the choice is
   deliberate, not a blocker.

---

## Summary table

| Asset | Verdict |
|---|---|
| `images/dispatcher.svg`, `nanonext-stack.svg`, `copy-panic.svg`, `share-once.svg` | OK to embed as-is (original) |
| `images/hex-mirai.svg`, `hex-mori.svg`, `hex-mizu.svg` | OK with attribution (official logos, MIT packages, author = Charlie Gao) |
| `_extensions/mcanouil/tabset/*` (1.4.2) | OK to embed as-is (MIT, notice present) |
| `_extensions/emilhvitfeldt/roughnotation/*` (2.1.0) | Removed 2026-12-09 (unused); provenance in §2a |
| `_extensions/emilhvitfeldt/codewindow/*` (1.6.0 + local patch) | OK to embed as-is (MIT, retroactive; LICENSE vendored, notice travels with copy) |
| `_extensions/emilhvitfeldt/zoom-vp/*` (0.2.0) | Removed 2026-12-09 (unused); provenance in §2c |
| `_extensions/emilhvitfeldt/arrows/*` (0.2.0) | Removed 2026-12-09 (unused); provenance in §2d |
| `images/lmjl.jpg` | OK to embed as-is (owner's own logo) |
| `_extensions/astdeck/*` (slidecrafting scripts + scss) | OK to embed as-is (original) |
| Quarto/reveal.js dist assets, Google Fonts (Jura), theme SCSS | OK (Quarto MIT/GPL; fonts referenced, not vendored) |
