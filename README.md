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

The models are too heavy to refit on GitHub, so the site is built from cached results:

1. From the project root, run `Rscript scripts/build_data.R` if the raw data changed, then `quarto render scripts/stats_v03_brms.qmd` (rendering the file explicitly re-executes it; a plain `quarto render` reuses the frozen results), then `quarto render index.qmd`.
2. Commit the updated `_freeze/` and push to `main`.
