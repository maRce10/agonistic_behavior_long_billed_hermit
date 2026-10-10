# long-billed_hermit_dear_enemy

Data on LBH aggression at La Selva Biological Station, 2013.

- **Repository**: <https://github.com/maRce10/long-billed_hermit_dear_enemy>
- **Website**: <https://marce10.github.io/long-billed_hermit_dear_enemy/>

## Structure

    .
    ├── .github/workflows/publish.yml   # renders & deploys the site to GitHub Pages on push
    ├── Scripts/
    │   ├── _quarto.yml                 # website config
    │   ├── index.qmd                   # landing page
    │   ├── stats_v02_brms.qmd          # Bayesian (brms) statistical supplement
    │   ├── qmd.css, fig_download.html  # styling / figure download buttons
    │   └── _freeze/                    # cached chunk outputs used by the site build
    ├── Data/                           # input data
    ├── Figures2/                       # figures written by the supplement
    └── Models/                         # cached brms fits (not tracked)

## Updating the site

The models are too heavy to refit on GitHub, so the site is built from cached results:

1. Run `quarto render` inside `Scripts/` locally.
2. Commit the updated `Scripts/_freeze/` and push to `main`.
