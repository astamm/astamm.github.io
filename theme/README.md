# theme/: shared building blocks for the course decks

This folder used to hold the shared theme SCSS. It now lives inside the
`astdeck` Quarto extension (`_extensions/astdeck/`); only the shared logo
remains here:

```
theme/
├── README.md                 # this file
└── logo/logo-cnrs.png        # CNRS logo used by every deck
```

The old `theme/scss/ensai-theme.scss` was renamed to
`_extensions/astdeck/astamm-theme.scss` (git history preserved), and
`resources/slidecrafting/` keeps the original copies of the slidecrafting
scripts + `styles_template.scss` for provenance — the canonical, build-time
copies are the ones bundled in the extension.

## The shared theme lives in the extension

All twelve course decks (Futureverse, The R Statistical Language,
Reproducible Workflows, Data Science with R — session-1..3 / 3 decks each)
render from a **single shared theme file**, `_extensions/astdeck/astamm-theme.scss`.

Decks declare it through the custom format key:

```yaml
format: astdeck-revealjs
```

which resolves (in `_extensions/astdeck/_extension.yml`) to

```yaml
theme:
  - default
  - styles_template.scss
  - astamm-theme.scss
```

`styles_template.scss` (also in the extension) is the reusable dark-canvas
layout layer (its brand variables carry `!default`); `astamm-theme.scss`
declares the brand after it, so its values win. The brand (palette, layout
classes, the accent engine, `.term` terminal blocks) is course-agnostic: there
is no per-course or per-deck SCSS.

The extension also bundles the deck-level infra — `code-pop.lua` filter, the
`codewindow`/`tabset` revealjs plugins, the nine slidecrafting scripts, and an
`include-after-body:` of those scripts — so any deck can be rebuilt standalone
with `quarto render <deck>.qmd --to astdeck-revealjs`.

## How to edit it

Edit `_extensions/astdeck/astamm-theme.scss`; all twelve decks pick up the
change on the next render. Do not fork it per deck. Layout-affecting rules (the
`0.70em` base size, `.paper-card` sizing, `.inv` handling, the `.stack`/`.code-pop`
pins, the accent engine) intentionally apply identically to all twelve sessions.
See `AGENTS.md` for the universal accent naming (`draft / review / release`
etc.) and for the gotcha that some selectors there are dormant on purpose and
must not be "cleaned up".

Each deck's front matter keeps only its varying keys (`title`, `subtitle`,
`logo`, `footer`, `include-in-header` for the banner string, and `knitr` chunk
options).

## Logo

`logo/logo-cnrs.png` (also mirrored at `resources/logo/logo-cnrs.png`) is
shared once. Decks set a per-deck `logo:` (e.g. `/images/lmjl.jpg`); a relative
path is blocked under `file://`, so absolute paths are used.

## Setup guides

The setup guide for the RR + base-R decks is a single `teaching/setup/setup-common.qmd`
(install R / Positron / Quarto / packages, plus Python via uv), with a separate
`teaching/setup/setup-rr.qmd` for the reproducible-workflows content.
