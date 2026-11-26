# long-billed_hermit_dear_enemy

Territorial aggression in lekking Long-billed Hermits (*Phaethornis longirostris*) at La Selva Biological Station, Costa Rica, 2013: data, code and statistical supplement.

- **Repository**: <https://github.com/maRce10/long-billed_hermit_dear_enemy>
- **Website**: <https://marce10.github.io/long-billed_hermit_dear_enemy/>

## Structure

    .
    ├── .github/workflows/publish.yml   # renders & deploys the site to GitHub Pages on push
    ├── _quarto.yml                     # website config
    ├── index.qmd                       # landing page (summary of main results)
    ├── qmd.css, fig_download.html      # styling / figure download buttons
    ├── _freeze/                        # cached chunk outputs used by the site build
    ├── scripts/
    │   └── stats_v02_brms.qmd          # Bayesian (brms) statistical supplement
    ├── data/raw/                       # input data
    ├── output/
    │   ├── figures/                    # figures written by the supplement
    │   ├── tables/                     # Table S1 exports
    │   └── models/                     # cached brms fits (not tracked)
    ├── manuscript/                     # manuscript versions (.docx)
    └── archive/                        # previous analyses no longer used

## Updating the site

The models are too heavy to refit on GitHub, so the site is built from cached results:

1. From the project root, run `quarto render scripts/stats_v02_brms.qmd` (rendering the file explicitly re-executes it; a plain `quarto render` reuses the frozen results), then `quarto render index.qmd`.
2. Commit the updated `_freeze/` and push to `main`.
