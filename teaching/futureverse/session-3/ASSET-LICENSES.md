# Asset & license audit — session-3.qmd ("Parallel data science: purrr & tidymodels")

Audit date: 2026-12-09. Scope: every vendored/bundled library and artwork used by
`teaching/futureverse/session-3/session-3.qmd` and its shared dependencies
(`_extensions/`, `resources/slidecrafting/`, `images/lmjl.jpg`, theme SCSS).
Verdicts assume the deck is published openly on GitHub Pages (redistribution of
page assets). MD5 hashes are given so the vendored copies can be re-verified
against upstream.

---

## 1. Artwork in `teaching/futureverse/session-3/images/`

### 1a. Hex logos — OK with attribution (official package artwork, vendored verbatim)

| Path | What it is | License | Provenance |
|---|---|---|---|
| `images/hex-purrr.png` | Official purrr hex logo | MIT | **Byte-identical copy of `man/figures/logo.png` in `tidyverse/purrr` @ `870696c7d9f3`** (MD5 `e982d6107abb499b8e8dd0132e7b2400`) |
| `images/hex-tidymodels.png` | Official tidymodels hex logo | MIT | **Byte-identical copy of `man/figures/logo.png` in `tidymodels/tidymodels` @ `988cae71bb8d`** (MD5 `d42e8bdf91875460cf78dc7d5216a65e`) |
| `images/hex-tune.png` | Official tune hex logo | MIT | **Byte-identical copy of `man/figures/logo.png` in `tidymodels/tune` @ `2b9b01d49907`** (MD5 `0cd3193253d3ca73eaddd3ff8e4e37a3`) |
| `images/hex-recipes.png` | Official recipes hex logo | MIT | **Byte-identical copy of `man/figures/logo.png` in `tidymodels/recipes` @ `59831dc40a36`** (MD5 `eb7932ae067cfd282942c9521e172f0e`) |
| `images/hex-parsnip.png` | Official parsnip hex logo | MIT | **Byte-identical copy of `man/figures/logo.png` in `tidymodels/parsnip` @ `815828f0d18c`** (MD5 `0a91e9a9bfccf4c4c5d23f7890ebe250`) |
| `images/hex-workflows.png` | Official workflows hex logo | MIT | **Byte-identical copy of `man/figures/logo.png` in `tidymodels/workflows` @ `33f6772550ec`** (MD5 `24dd2950327b31e710a8bb83cb39e945`) |
| `images/hex-rsample.png` | Official rsample hex logo | MIT | **Byte-identical copy of `man/figures/logo.png` in `tidymodels/rsample` @ `45c2e39775ef`** (MD5 `741e878bfd567869a69cce3f1459d994`) |

All seven are the packages' published logos (verified by MD5 against the `main`
branches of each repo, commit SHAs recorded 2026-12-09). The packages are MIT
licensed (DESCRIPTION `License:` fields). The logos live under `man/figures/`,
i.e. inside the MIT-licensed package sources; no separate artwork license
exists. No embedded fonts or raster sub-images (PNG vector art, single file
each).

Verdict: **OK with attribution.** Re-embedding is MIT-permitted; the MIT terms
ask that the copyright notice travel with substantial portions. Recommended:
one attribution line near the slide 2.2 hex trio and a note in the References
slide, per the "Hex logo credit" pattern.
