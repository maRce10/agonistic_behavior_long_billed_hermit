# dear_enemy_long_billed_hermit

Agonistic encounters of territorial Long-billed Hermits (*Phaethornis longirostris*) at three leks (CCL, LOC, SUR), La Selva Biological Station, Costa Rica, 2013: raw data, data rebuild, code and statistical analysis.

- **Repository**: <https://github.com/maRce10/dear_enemy_long_billed_hermit>
- **Website**: <https://marce10.github.io/dear_enemy_long_billed_hermit/>

## Structure

    .
    ├── .github/workflows/publish.yml   # renders & deploys the site to GitHub Pages on push
    ├── _quarto.yml                     # website config
    ├── index.qmd                       # landing page (summary of main results)
    ├── qmd.css, fig_download.html      # styling / figure download buttons
    ├── _freeze/                        # cached chunk outputs used by the site build
    ├── scripts/
    │   ├── build_data.R                # builds data/processed/ from the raw field files
    │   └── stats_v03_brms.qmd          # statistical analysis (brms)
    ├── data/
    │   ├── raw/                        # raw field files (live observations, video log, coordinates, captures)
    │   └── processed/                  # interactions, sessions, territories, morphology, time corrections
    ├── output/
    │   ├── figures/                    # figures written by the analysis
    │   ├── tables/                     # table exports and key_results.rds/json
    │   └── models/                     # cached brms fits (not tracked)
    ├── manuscript/                     # manuscript versions (.docx)
    └── archive/                        # previous analyses no longer used (v02 analysis on the old processed data)

## Updating the site

GitHub Actions only assembles the site; it does not run any R analysis. The brms models are fitted locally and their results reach the site through files committed to the repository:

1. From the project root, rebuild the data if the raw files changed: `Rscript scripts/build_data.R`.
2. Re-run the analysis: `quarto render scripts/stats_v03_brms.qmd`. Naming the file forces the code to run again; a plain `quarto render` only replays the cached results in `_freeze/`. Fitted models are cached in `output/models/` (not tracked), so on a fresh clone every model is refitted, which takes several hours.
3. Update the landing page: `quarto render index.qmd`.
4. Commit `_freeze/` and `output/figures/` and `output/tables/`, and push to `main`. The workflow then renders the site from these files and deploys it.
