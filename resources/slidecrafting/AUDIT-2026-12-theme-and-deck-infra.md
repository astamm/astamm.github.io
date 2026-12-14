# Audit — theme refactor, deck infra, code-pop rebuild contract, futureverse credits

Date: 2026-12-10/11. Scope: the 12 revealjs course decks and their shared
slidecrafting infrastructure. Follows the 5-phase plan
(`~/.posit/assistant/plans/2026-12-10-1102-theme-refactor-credits-plan.md`).
No `git push` was performed (auto-blocked until the user asks).

## 1. Decision: adopt a custom Quarto format extension (`astdeck`)

**D1 (user-approved):** the shared deck infrastructure now ships as a custom
format extension, `_extensions/astdeck/`, and every deck declares

```yaml
format: astdeck-revealjs
```

"Why an extension": the broken code-pop rebuild contract (goal 2) is a packaging
problem — attendees could view/copy code but could not rebuild because the
theme/scss/filter/plugins infra was scattered in repo-internal paths. A
contributed format extension is also the *only* structural consolidation that
respects the `_quarto.yml` rename-bug constraint (top-level `format.revealjs`
in this website project triggers a Quarto "os error 2"; comment at
`_quarto.yml` ~line 441 documents this). The extension carries everything a
deck needs to rebuild standalone:

- `_extension.yml` — `contributes: formats: common: filters: [code-pop.lua]`,
  `revealjs-plugins: [codewindow, tabset]`,
  `revealjs: theme: [default, styles_template.scss, astamm-theme.scss]`,
  viewport (`1280×700`, `margin: 0`, `center: false`,
  `auto-animate-duration: 0.9`, `number-sections: true`, `code-overflow: wrap`),
  and `include-after-body:` with the 9 slidecrafting scripts.
- `code-pop.lua`, `styles_template.scss` — copies of the originals in
  `resources/slidecrafting/` (kept for provenance; byte-identical, verified).
- `astamm-theme.scss` — `git mv` of `theme/scss/ensai-theme.scss` (history
  preserved; rename staged as `R`).
- `_extensions/astdeck/_extensions/{emilhvitfeldt/codewindow, mcanouil/tabset}`
  — vendored plugins, moved inside the extension.
- 9 HTML slidecrafting scripts (byte-identical to `resources/slidecrafting/`).

### Naming

`ensai-theme.scss` → `astamm-theme.scss` (permalink-following rename; git
history preserved via `git mv`). 19 tracked references updated: 12 deck YAMLs,
`_quarto.yml` comment, `theme/README.md` (rewritten), and both ASSET-LICENSES
docs.

## 2. Theme reorganization (goal 1) — no behavior change

`astamm-theme.scss`: 3,217 → 3,247 lines, organized under 9 top-level
`/* ==== */` banners (I Brand/defaults, II Slide chrome, III Cards/grids/
callouts, IV Per-slide widgets, V Callout-desc/popup, VI Dense/compound,
VII Simulators/timing, VIII Per-deck overrides, IX Keyframes-global).
11 `@keyframes` moved to the tail (global; order-independent). The
bytes-identical duplicate `.menu-slide > .callout-desc` block (a copy of
`.serialize-slide > .callout-desc`) merged. Header comment refreshed (12 decks,
extension paths).

**Verification (behavior-preserving):** compiled CSS before/after is
rule-identical after brace-aware keyframe stripping; keyframe name sets equal
(10 names). CDP layout probe unchanged on the reorged theme: n=20→636,
n=27→618, n=31→427, n=33→665, refs n=34→611 — matches the golden values.

**"Prefer Quarto extensions" resolution:** the `quarto-ext` catalog contains
no third-party extension that reproduces the current layout (theme, accent
engine, `.term` terminal, refs/credit styling). The instruction therefore
resolves to *packaging our own* extension for the shared infra — nothing
external replaces the custom SCSS. Kept as SCSS: everything that is layout,
palette, or class-based. The 9 `include-after-body:` files are all pure JS
(Reveal on-the-fly sizing, DOM wrapping, text-node surgery) — none can become
SCSS (see §4); their *widget classes* (`.spread`, `.queue-sim`, `.async-sim`,
`.prog-sim`, `.cli-demo`, `.chunk-sim`, `.paper-adv-*`, `.mono-tt`) are styled
in the theme, which is the correct home.

## 3. YAML audit (goal 3): declare only what is used

`include-after-body` per-deck entries are **gone from all 12 decks** — the
extension's `include-after-body:` carries **all 9 scripts** (Q1/Q2 decisions:
"all 5 in extension", "universal 4 + fv1 5"), and deck-level
`include-after-body:` merges with extension-level (spike-verified). Every deck
front matter now keeps only its varying keys: `title`, `subtitle`, `logo`,
`footer`, `include-in-header` (banner string), `knitr` chunk options.
Diff stat: 12 files changed, ~108 insertions / ~367 deletions.

### Per-deck usage (pre-prune audit)

| include-after-body file | used by |
| --- | --- |
| spread-script | rsl1-3, rw1, rw2, fv2, fv3 (not dsr-3, rw3, fv1) |
| mono-whitespace | all 12 |
| logo-link | all 12 |
| paper-adv-popup | rsl1-3, rw1-3, fv1-3 (not dsr-3) |
| queue-sim / sim-async / sim-progress / sim-cli / sim-chunk | only fv1 |

| plugin / filter | used by |
| --- | --- |
| codewindow | fv1-3, rsl1-3, rw1-3 (not dsr-3) |
| tabset | rsl1 (6), fv2, fv3 (fv1/rw1/dsr = 0) |
| code-pop.lua | all 12 |

Bundling all of these in the extension is simpler than per-deck pruning and is
behavior-preserving (verified: all 12 decks render with identical theme CSS
and correct script wiring — code-pop markers, updateSpreads×3, paper-adv-close,
codewindow+tabset plugins, slide-logo, and fv1's 5 sims all active).

## 4. Why the `include-after-body:` HTML cannot become SCSS

All 9 files are pure JavaScript with **zero inline `<style>`** — they mutate
the DOM at runtime (Reveal sizing, logo anchoring, text-node surgery for
mono-whitespace, simulators). SCSS compiles to declarative CSS and cannot
express DOM mutation. The CSS those widgets **need** already lives in the
theme SCSS, which is the correct/only place. Conclusion: audit answer is
"keep JS in after-body, keep their CSS in the theme" — done, with the JS now
centralized in the extension.

## 5. Code-pop rebuild contract fix (goal 2)

**Before:** attendees could view/copy code (code-pop reads on-disk qmd source)
but a rebuild required `theme/scss/`, `resources/slidecrafting/`, and the root
`_extensions/`, scattered across the repo.

**After:** the deck infrastructure is a self-contained Quarto extension. Any
deck rebuilds standalone:

```bash
git clone https://github.com/astamm/astamm.github.io.git
cd astamm.github.io
quarto render teaching/futureverse/session-1/session-1.qmd --to astdeck-revealjs
```

No root `setup.qmd` exists (the stale `theme/README.md` claimed one); the real
targets are `teaching/setup/setup-common.qmd` (R/Positron/packages) and
`teaching/setup/setup-rr.qmd` (Quarto/Python/git/Connect) — no deck currently
links to a setup guide, so the README is the contract, pointing at the
teaching index. Package/environment contract is covered by those setup guides;
code in code-pop panes is copy-paste runnable once packages are installed.

## 6. Credits (goal 4) — futureverse material

Added one credit bullet to each futureverse refs slide (fv1/fv2/fv3),
matching the existing citation style:

- "Ideas from H. Bengtsson (tutorials/talks/website) and C. Gao (blog
  posts/websites)."

fv3 is the layout-critical deck (refs-compact at 0.90em sits at the one-line
wrap ceiling; credit bottom ≈653 vs footer band 661). Two separate credit
bullets overflowed the refs slide (worst-bottom 694). Lever used: **trim
citation text, not font size** — merged to a single compact bullet across all
three decks.

**Pre-existing refs-slide overflows found while probing fv1/fv2** (both
present before the credit edits): fv1 refs worst-bottom 668, fv2 752 — both
past the 661 footer line. Root cause: the round-3 session-3 tuning scoped the
0.90em refs override to `section.inv#references`, but fv2's References slide
shares the plugin-default `id="references"`, so the "session-3 only" 0.90em
rule was silently inflating fv2's refs (rendered at 26.01px = 0.90em, not
0.72em compact). Fixed by scoping the override to a `.refs-s3` marker class on
session-3's refs slide only, and making fv1's 12-item refs list
`.refs-compact` (it was the only futureverse deck still at plain 0.82em).

CDP-probed all three after the fix: fv1 refs worst-bottom **590** (was 668),
fv2 **659** (was 752), fv3 **652** (unchanged — the pre-credit golden value).
Because the scoping edit recompiles the theme for *every* deck, all 12 decks
were re-rendered and the non-fv families spot-checked (rsl2/rw2/dsr10) — all
exit 0, theme CSS byte-identical apart from the trailing autogenerated hash.
A full fv3 sweep was re-run after the scoping change (n=20→636, n=27→618,
n=31→427, n=33→665, refs n=34→652 — all golden values intact), so the
`#references` → `.refs-s3` selector change disturbed no other session-3 slide;
12_PCA's References slide uses plain bullets (no refs-list/refs-compact
classes) and is unaffected.

## 7. Verification & commits (per plan P5)

Commit 1: P1 theme rename+reorg (scss only, no freeze re-stage needed).

Commit 2: P2+P3 extension + YAML conversion + README/ASSET-LICENSES updates —
freeze files re-staged (`git diff _freeze/**/execute-results/html.json`
inspected; query/figure outputs moved with the front-matter hash changes:
futureverse-downloads-1.png, rsl2 unnamed-chunk-14/15/16, rsl3
unnamed-chunk-3/42).

Commit 3: P4 credits + `.refs-s3` scss scoping + fv1 `.refs-compact` — fv1-3
re-rendered, freeze re-staged; report (this file) written.

Full frozen CI render at the end (fresh full-site render + site-wide check),
then freeze files staged. `talks/` untouched (pre-existing dirty files from
`da6e371` left exactly as-is). No push.

## Open items

- Fate of `resources/slidecrafting/` originals: **keep for provenance**
  (ASSET-LICENSES references them; extension holds the canonical build-time
  copies). Recommended, confirmed keep.
- Report location: plan default `resources/slidecrafting/AUDIT-2026-12-...`
  (this file).
- 2026-12-14 follow-up pass (items since the 2026-12-11 distribution):
  - Root `_extensions/{emilhvitfeldt,mcanouil}/` removed (commit `d6e09bd`) —
    nested copies inside astdeck are canonical and identical.
  - `quarto add astamm/astdeck` shorthand re-verified **working** on
    Quarto 1.11.9 (install path `_extensions/astdeck/`, repo renamed from
    `custom-revealjs` 2026-12-14 so names align).
  - Deck-rebuild recipe generalized to `teaching/index.qmd`; futureverse page
    links to it (commit `1e2432d`).
  - Codewindow licensing: mcanouil migration evaluated, **not drop-in**
    (commit `cfa676e`); kept as-is with documented red flag. **Resolved**
    2026-12-14: upstream added a retroactive MIT LICENSE (see "Licensing
    note"), red flag cleared, notice-in-copies recorded; astdeck README
    updated and pushed (astdeck `main`, commit below).
  - Optional tightening (not done): vendor the upstream MIT LICENSE into the
    vendored `emilhvitfeldt/codewindow/` dir (website `_extensions/` and the
    astdeck repo) so the notice travels with the copy itself, satisfying MIT's
    notice-in-copies requirement literally rather than via ASSET-LICENSES /
    README attribution. Deferred; ASSET-LICENSES and the astdeck README carry
    the attribution meanwhile.
  - 2026-12-14 course-site rework: session-2/session-3 labs reworked (bench::mark
    everywhere, evaluated tasks 8/9/10, collapsible solution boxes, Python setup
    via uv/`mizu_py_launcher`); astdeck README branding/provenance pushed earlier
    at `0b2803a`; the MIT update here is committed with this report's follow-up
    pass.

## 8. Distribution: `astdeck` extension repo (2026-12-11)

The deck extension now ships from a dedicated public repo so attendees can
install it with one command and rebuild any deck standalone:

- Repo: [`astamm/astdeck`](https://github.com/astamm/astdeck)
  (public, default branch `main`; renamed from `custom-revealjs` on
  2026-12-14 so the repo name matches the extension directory), containing
  only `_extensions/astdeck/` (the extension + nested codewindow/tabset
  plugins).
- Release `v0.1.0` attaches `astdeck.zip` (the extension directory) — the
  asset and `/releases/latest/` URL survive the rename (old repo name 301s to
  the new one).
- Install (proven end-to-end — fresh project, `quarto add`, then render of
  session-3.qmd, exit 0):

  ```bash
  quarto add astamm/astdeck
  ```

  (the shorthand resolves the extension zip; the codeload form
  `quarto add https://codeload.github.com/astamm/astdeck/zip/refs/heads/main`
  and the release-asset form
  `quarto add .../astdeck/releases/latest/download/astdeck.zip` also work).

- The `quarto add astamm/astdeck` shorthand re-verified working on Quarto
  1.11.9 (2026-12-14). It installs to `_extensions/astdeck/` — the same path
  as the extension directory (repo name now matches, no quirk). Decks declare
  `format: astdeck-revealjs`; a plain `quarto render <deck>.qmd` uses it
  (no `--to` needed — re-verified on a scratch project).
- The course home page (`teaching/futureverse/index.qmd`, Materials section)
  documents the install + `<deck>.qmd --to astdeck-revealjs` render recipe,
  pointing at the setup guides for the R packages. 2026-12-14: generalized —
  the recipe now lives once on `teaching/index.qmd`
  ("Rebuilding the slide decks"), and the futureverse page links to it.
- Cleanup: 2026-12-14 the redundant root `_extensions/{emilhvitfeldt,mcanouil}/`
  directories were removed (commit `d6e09bd`) — the nested copies inside
  astdeck are canonical and identical.

## Licensing note (vendored plugins)

The two revealjs plugins moved inside the extension are unchanged relocations
of files already tracked at `_extensions/{emilhvitfeldt,mcanouil}/` since
`d7342fd` (this refactor adds nothing). `mcanouil/tabset` carries an MIT
LICENSE (redistribution permitted). `emilhvitfeldt/codewindow` is **Emil
Hvitfeldt's `quarto-revealjs-codewindow` v1.6.0** (per its `_extension.yml`).
Note that the MIT `mcanouil/quarto-code-window` repo (sometimes flagged as the
license for codewindow) is a *different extension* (lua-based, `code-window`
dir, author Mickaël Canouil) — it does **not** license this vendored Emil
Hvitfeldt copy. The mcanouil MIT covers only tabset here.

**2026-12-14 — codewindow license status: RESOLVED (MIT, retroactive).** The
upstream repo `EmilHvitfeldt/quarto-revealjs-codewindow` now carries an MIT
LICENSE (spdx `MIT`; `MIT License, Copyright (c) 2023-2026 Emil Hvitfeldt`),
and its README states MIT "applies to all versions of the extension, including
releases made before the license file was added" — so the grant is retroactive
to our vendored v1.6.0, clearing the red flag below. The README also notes
some file icons are adapted from Simple Icons (CC0). Two implications recorded:

- **Notice in copies**: MIT asks that the copyright notice travel with copies
  / substantial portions. The vendored codewindow dir ships no LICENSE file or
  header; the course repo's ASSET-LICENSES (§2b) and the astdeck README now
  carry the MIT attribution instead. (Vendoring the upstream LICENSE file into
  the codewindow dir remains an optional tightening — deferred; see Open
  items.)
- **Local patch**: `codewindow.js` is v1.6.0 plus the documented
  fragment-ordering patch (~18 lines) — a local derivative of MIT code,
  permitted with the same notice.

**2026-12-14 — migration to mcanouil's extension evaluated, not drop-in:**
surveyed the decks (10 files, ~190 `.codewindow` uses) and mcanouil's
reference. The decks rely on Emil-plugin behaviors mcanouil's does not
implement, so a swap is a feature regression, not a licensing fix:

- **Per-block `width=`** — `width="100%"` / `76%` / `70%` … (49 uses) positions
  codewindows beside other slide content. mcanouil has **no per-block width**
  (widths are theme-level CSS, no per-block attribute).
- **Fragment-driven multi-tab advancing** — the local patch (codewindow.js
  ~311–329) exists so `.fragment` spans advance codewindow tabs as a slide
  steps. mcanouil's is click-tab (HTML) with no fragment-advance for revealjs.
- **RevealJS support** — mcanouil documents "HTML formats and Typst"; revealjs
  isn't a listed target, and the filter-based design differs from the
  `revealjs-plugins` entry Emil's uses.
- **SCSS coupling** — the theme targets Emil's DOM (`.cw-roles`, `.cw-gone`,
  `cw-fragment-trigger`, the 0.45em baseline, `.codewindow .cell` live-chunk
  scaffolding). None of that exists in mcanouil's output.

So migrating means rewriting ~190 fences (new attribute names, dropped
`width=`), reworking the theme SCSS layer, re-plumbing the tabs,
re-verifying the CDP-verified golden geometry on 4+ decks — a large,
slide-visible change, for a licensing gap that predates this refactor and
has since been **closed by upstream's retroactive MIT LICENSE** (2026-12-14,
above). Keep the vendored Emil codewindow; the red flag is cleared; the only
remaining item is the MIT notice-in-copies note (recorded in ASSET-LICENSES
§2b and the astdeck README). Migration remains viable later if decks are ever
re-authored without per-block widths / fragment tabs.
