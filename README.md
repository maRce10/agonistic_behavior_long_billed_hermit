# Resident body size rather than a dear enemy effect shapes agonistic encounters on a hummingbird lek

Data, code and statistical analysis for a study of agonistic encounters between territorial male Long-billed Hermits (*Phaethornis longirostris*) at three leks (CCL, LOC and SUR) at La Selva Biological Station, Costa Rica, in 2013.

- **Website** (results summary and full analysis): <https://marce10.github.io/agonistic_behavior_long_billed_hermit/>
- **Repository**: <https://github.com/maRce10/agonistic_behavior_long_billed_hermit>

## Background

Male Long-billed Hermits defend small territories on leks, where they sing to attract females. Residents are challenged both by neighboring territory holders and by non-territorial floaters trying to take over a territory. Under the *dear enemy* hypothesis, residents should respond less aggressively to familiar neighbors, who are a smaller threat, than to floaters. Alternatively, how a contest escalates may depend less on who the opponent is than on differences in fighting ability, such as body size, weapon length (the hooked bill tip) and experience. In that case a further question is how contestants assess ability: only their own (self-assessment), their own relative to the opponent's (mutual assessment), or only the opponent's (opponent-only assessment).

## Questions

1. Do residents treat neighbors and floaters differently (dear enemy effect)?
2. Do body size, bill-tip length and territorial experience shape agonistic behavior, and do they act through the resident's traits, the intruder's traits or the difference between the two males?
3. Do familiarity between neighbors, position in the lek, territory area or later territorial tenure relate to agonistic behavior?
4. Do males differ consistently in their agonistic behavior?

## Data

- 277 coded agonistic interactions: 85 from live focal observations (72 sessions, about 70 h) and 192 from video recordings of single perches.
- 25 color-banded territorial males on 102 male-days.
- Opponents: territorial neighbors (167 interactions), floaters (54) and unidentified birds (56). Unidentified intruders are not a biological category, so they are never compared with the other two classes.
- Each interaction was coded for the number of display elements, its duration and whether it ended in a chase.
- Male traits: body size (first principal component of the morphology), bill-tip length, first-year vs. experienced territory holder, distance to the lek center and territory area.

Rates of intrusion use live sessions only, because observers watched the whole territory while each video covered a single perch.

## Analysis

All models are Bayesian regressions fitted with [`brms`](https://paul-buerkner.github.io/brms/) and Stan (`cmdstanr`). Display (negative binomial), duration (Gamma) and chase ending (Bernoulli, with display as a predictor) are modeled jointly.

- **Model A** (all interactions): opponent class, resident body size, bill tip and experience, with random effects for the resident, the intruder and the male-day.
- **Model B** (interactions between two identified territorial males): resident-minus-intruder differences in size, bill tip and experience, with a multiple-membership random effect for the two males and a random effect for the pair. A variant with the two males' traits entered separately tests self- vs. mutual assessment.
- Further analyses cover equivalence tests (regions of practical equivalence), sensitivity analyses, familiarity, lek position, chase initiation, intrusion rates, repeatability and variance partitioning, and tenure.

## Main results

- **No dear enemy effect.** Interactions with neighbors and floaters did not differ in display, duration or chase ending; differences larger than two-fold in display or duration are very unlikely.
- **Resident size.** Interactions with larger residents contained fewer display elements, and in contests between neighbors only the resident's size mattered. Display was scored for both males, so this fits either self-assessment by the resident or assessment of the resident by the intruder; an analysis of winner and loser sizes could not separate the two. In a cross-validation comparison, only the resident's traits helped predict display, and no traits of either male helped predict duration, escalation or who won.
- **Relative condition.** No difference between the two males in size, bill tip or experience clearly predicted display, duration or chases, and evenly matched males did not have longer or more escalated contests, as mutual assessment would predict.
- **Experience (suggestive).** In contests between neighbors, first-year residents tended to display more, yet their encounters with experienced neighbors tended to end in a chase less often. Neither effect clearly improved prediction in cross-validation, and the second depended in part on a single male.
- **Graded escalation.** Display and chases are successive stages of the same interaction: interactions with more display more often went on to a chase. This describes how contests escalate rather than what drives escalation, so display was used as a covariate in the chase model.
- **No effects** of familiarity between neighbors, lek position, territory area or later tenure.
- **Individual consistency.** Display was repeatable within interactions with neighbors, and the resident accounted for about a third of its variance.

Estimates, credible intervals, tables and figures are on the [website](https://marce10.github.io/agonistic_behavior_long_billed_hermit/).

## Structure

    .
    ├── .github/workflows/publish.yml   # renders & deploys the site to GitHub Pages on push
    ├── _quarto.yml                     # website config
    ├── index.qmd                       # landing page (summary of main results)
    ├── figures.qmd                     # main and supplementary figures page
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

## Reproducing the analysis

Requires R with `brms`, `cmdstanr` (and CmdStan), `posterior`, `bayesplot`, `tidyverse`, `readxl`, `patchwork`, `viridis`, `corrplot`, `knitr`, `jsonlite` and `brmsish` (GitHub: maRce10/brmsish), plus [Quarto](https://quarto.org). From the project root:

    Rscript scripts/build_data.R                  # data/raw -> data/processed
    quarto render scripts/stats_v03_brms.qmd     # fits all models, writes figures and tables
    quarto render index.qmd                      # results summary page

Fitted models are cached in `output/models/` (not tracked), so a first run refits every model, which takes several hours.

## Citation

Araya-Salas, M., Gonzalez, P., *et al.* (in preparation). Resident body size rather than a dear enemy effect shapes agonistic encounters on a hummingbird lek. *Behavioral Ecology*. Please cite the paper once published; until then, cite this repository.
