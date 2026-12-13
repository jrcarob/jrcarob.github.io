# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## What this is

A [Quarto](https://quarto.org/) website (`project: type: website`) for José Caro's academic personal site (assistant professor, Córdoba University): about page, teaching, research/publications, conference talks, a blog, CV, and a "Demography" section with R-based data dashboards. There is no application server or build pipeline beyond Quarto's own render — this is a static site.

## Commands

- **Preview locally (live reload):** `quarto preview` — configured in `_quarto.yml` to serve on port 5555 and open a browser.
- **Render the full site:** `quarto render` — outputs to `_site/` (gitignored).
- **Render a single page:** `quarto render path/to/file.qmd` — much faster than a full rebuild when iterating on one post/page.
- **Deploy:** the site is published through GitHub Pages with `quarto publish gh-pages`. The user does all commits and deploys personally: Claude never runs `git commit`, `git push` or `quarto publish`; it prepares the work locally and gives the exact commands. The user's routine is `git add` → `git commit` → `git push origin main` → `quarto publish gh-pages` (`main` holds the source, `gh-pages` the rendered site, live at carobarrera.com). The old `deploy.sh` rsync script was removed in 2026-09.
- **R environment:** the project uses `renv` (see `renv.lock`, `.Rprofile` auto-activates it). Run R/Quarto commands from an R session that has sourced `renv/activate.R` (RStudio does this automatically via the `.Rproj`), or run `Rscript -e 'renv::restore()'` once to sync packages before rendering for the first time.
- **Run `Rscript` from the project root**, never from a subfolder: `renv` is activated by the root `.Rprofile`, so a script run from e.g. `demography/2026_fertmap/` silently uses the global library and fails on packages like `writexl` or `rnaturalearth`. Scripts in post folders therefore use root-relative paths (`Rscript demography/2026_fertmap/fertility_map.R`).
- **Draft posts:** name the file `_index.qmd` (Quarto skips files starting with `_`, so a full render won't publish it) and set `draft: true`. Preview a draft on its own with `quarto preview path/to/_index.qmd --port 5556 --no-browser` so it doesn't clash with the main preview on 5555. It renders without the site navbar; that's expected. To publish: rename to `index.qmd`, drop `draft: true`, add a card to the section's `index.qmd`, and delete the stray `_index.html` and `_index_files/` the preview leaves behind.

There is no separate lint/test suite — correctness is verified by rendering and visually checking output in `_site/`.

**After any content or config change, open the affected page in the browser to confirm it visually before considering the task done.** Start `quarto preview` (or reuse a running one — check `lsof -i :5555` first, since a stale preview process racing a manual `quarto render` will corrupt `_site` output), then navigate to the changed page with the Chrome tools and screenshot it. Kill the preview server when finished with `pkill -f "quarto.js preview"`. The process runs as `deno … quarto.js preview`, so `pkill -f "quarto preview"` silently misses it.

## Structure and rendering model

- `_quarto.yml` is the single source of truth for site-wide config: navbar, footer, theme (`html/ath.scss`), bibliography (`files/bib/references.bib` + CSL), and which files get rendered (`*.qmd`/`*.md`, excluding `etc/`).
- Each top-level content section (`teaching/`, `research/`, `talks/`, `blog/`, `demography/`, `apps/`, `cv/`, `now/`) has its own `index.qmd` and, for listing-style sections, a `_metadata.yml` that sets section-wide defaults (banner color, TOC behavior, default author/execute options). When adding a page to one of these sections, check its `_metadata.yml` first rather than repeating options per-page.
- `blog/` and `research/articles/` are organized as dated/slugged subdirectories (e.g. `blog/2026/09/`, `research/articles/2026_emh/`), each with its own `index.qmd` — this is a Quarto listing pattern, not a blog engine. New posts/articles follow the existing folder-per-entry convention.
- `html/<section>/listing.ejs` templates control how each section's listing page renders its item cards; `html/research/title-block.html` is a custom partial used via `template-partials` in `research/_metadata.yml`.
- `demography/` and `apps/` contain writeups of R/Shiny dashboards (e.g. `demography/2026_shinyapp/`), each is a Quarto post describing and linking to an externally-hosted Shiny app (shinyapps.io) rather than an embedded live app — the `.R` files here are documentation artifacts, not part of the Quarto build.
- `demography/2026_fertmap/` (published 2026-12-11): world map of the 2015–2025 change in TFR. `fertility_map.R` reads `birthgauge_tfr.csv` (registered TFR compiled by @BirthGauge, hand-transcribed from the screenshot `tfr.png`; `.xlsx` copy has a notes sheet) → `fertility_map.png`. `fertility_map_un.R` downloads UN WPP 2024 from Our World in Data → `fertility_map_un.png`, used as the comparison figure. To update the data, edit the CSV and re-run the script; both scripts share the label lists (`inside_extra`, `outside_iso3`, `west_eu`/`east_eu` nudges), so keep them in sync. The one intended difference: the UN script also pushes the Japan, South Korea, Taiwan, Hong Kong, Macao and Philippines labels to the right.
- `_extensions/` holds installed Quarto extensions (`quarto-ext`, `schochastics`) — don't hand-edit; manage via `quarto add`.
- `_freeze/` caches computed output for `freeze: true` documents so unchanged code chunks aren't re-executed on render; delete a specific subfolder there if a page's cached output needs to be forced to regenerate.
- `cv/` is a mixed target. The real CV source is `cv/cv.tex` (`twentysecondcv.cls`), compiled to `cv/cv.pdf` with pdflatex outside the Quarto render: "Compile PDF" in RStudio, or `latexmk -pdf cv.tex` from `cv/`. `cv/cv.Rmd` is the unused vitae template sample (Marie Curie), so don't edit it. The last section of the CV includes `../talks/map/map.png`. `cv/index.qmd` embeds `cv.pdf` and is frozen, so re-render it with `quarto render cv/index.qmd` after changing it. The top of that page shows `cv/research4.png` (from `cv/researcher.R`) and the talks map side by side in a `.cv-figs` layout (65/35, widened with CSS in the page's own style block; `fig-cap-location: bottom` on this page because the site-wide margin captions break the layout, and Quarto's `.column-page` class doesn't work on it).
- `talks/map/map_talks.R` → `talks/map/map.png`: map of research stays (blue) and in-person talks (brown). Talk cities come from `talks/talks_*.yml` and are hand-entered in `places`; for stays, `n` only sets dot size (Rostock = 3, a 5-month stay; no duration label). The map is used only on the CV page and in the CV PDF, not on the Talks page. After re-running the script, recompile `cv.tex` and re-render `cv/index.qmd`.
- Root-level files that must live at the site root on deploy (`.htaccess`, `keybase.txt`, `pgp_ath.asc.txt`, verification HTML files) are declared under `resources:` in `_quarto.yml`; add new root-pinned files there rather than assuming file location is enough.

## Pending updates

Start each session from this list (details and decisions live in Claude's project memory, `project_next_session_todo.md`). Everything stays local. The user makes all commits and deploys personally; Claude prepares the files and gives the exact commands.

Last session: 2026-12-13: Google Scholar citations bumped to 67 in `cv/researcher.R`, `research4.png` and `cv/index.qmd` regenerated (the CV PDF does not use this plot). Before that, 2026-12-11: Full `quarto render` passed (only the known `description-meta` and downlit/xml2 warnings) and the CV and Talks pages were checked in the browser. The talks map title is now "Stays and presentations, 2019-2027", and `cv.pdf` and `cv/index.qmd` were rebuilt with it.

1. Commit and deploy, done by the user. Nothing from 2026-12-08 or 2026-12-11 is committed yet (2026-12-11 also added Cigestur 2026 to `talks/talks_2026.yml`, Córdoba = 5 on the map, CV rebuilt; research plot refreshed to December 2026 and the 2021 RSS talk city in the CV fixed to Manchester). Stage exactly this (it leaves out `demography/2026_fertmap/IMG_3545.JPG` (the @data_stern map that inspired the post), the LaTeX build files and the unused `files/map.jpg`):
   ```
   git add CLAUDE.md cv/cv.tex cv/cv.pdf cv/index.qmd cv/research4.png cv/researcher.R _freeze/cv talks/map talks/talks_2021.yml talks/talks_2023.yml talks/talks_2025.yml talks/talks_2026.yml \
     research/articles/2026_pack-indemogR demography/2026_shinyapp/sticker.png demography/2026_inedemogR/sticker.png \
     demography/img/world-le.png demography/img/distribution.png _freeze/demography/2026_spain_age_distribution _freeze/demography/2026_worldwide_lexp \
     demography/index.qmd demography/img/fertmap.png _freeze/demography/2026_fertmap \
     demography/2026_fertmap/index.qmd demography/2026_fertmap/birthgauge_tfr.csv demography/2026_fertmap/birthgauge_tfr.xlsx \
     demography/2026_fertmap/fertility_map.R demography/2026_fertmap/fertility_map.png \
     demography/2026_fertmap/fertility_map_un.R demography/2026_fertmap/fertility_map_un.png demography/2026_fertmap/tfr.png
   git commit -m "CV and talks update: talks map, Aciek and Cigestur 2026, RSS typo, Dec 2026 CV and research plot, fertility map post"
   git push origin main
   quarto publish gh-pages
   ```
2. Fertility map post: published 2026-12-11 (card first on the Demography page, post dated 2026-12-11, UN map subtitle names "UN World Population Prospects 2024"). Nothing pending.
