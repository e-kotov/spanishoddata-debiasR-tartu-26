# Spanish mobility data validation

This repository contains the reproducible workflow and Tartu 2026
presentation for validating Spanish mobile-phone based mobility data against official
census commuting and population benchmarks.

The repository is a focused public extract. It intentionally excludes unrelated
experiments, private history, and downloaded source data.

The slides are published at
<https://www.ekotov.pro/spanishoddata-debiasR-tartu-26/>.

## Contents

- `_targets.R`: analysis pipeline.
- `R/`: helper functions used by the pipeline.
- `figures/`: figures (PNG) and result tables (CSV) written by the pipeline.
- `presentation/`: Quarto RevealJS source and media. The rendered slides are
  not committed; a GitHub Actions workflow renders them and publishes them to
  GitHub Pages on every push to `main`.

## Reproduce the workflow

Requirements:

- R 4.6.0 or a compatible recent R release
- Quarto for rendering the presentation
- Enough disk space and network access for approximately 1.6 GB of source data

Restore the R environment:

```r
renv::restore()
```

Run the complete workflow:

```r
targets::tar_make()
```

By default, downloaded files are cached in the gitignored `data-cache/`
directory. To use another location:

```bash
export SPANISH_OD_DATA_DIR=/absolute/path/to/cache
Rscript -e 'targets::tar_make()'
```

Render the presentation:

```bash
quarto render presentation/presentation.qmd
```

The committed figures and the published slides allow the results to be viewed
without downloading the source data or rerunning the workflow.

## Data and methods

The workflow downloads municipality-level mobility data through
[`spanishoddata`](https://cran.r-project.org/package=spanishoddata), commuting
benchmarks through [`ineapir`](https://cran.r-project.org/package=ineapir), and
2022 municipal population through
[`ineAtlas`](https://cran.r-project.org/package=ineAtlas). Bias measurement and
adjustment use [`debiasR`](https://github.com/de-bias/debiasR), locked in
`renv.lock` to commit `670b063` (main plus
[PR #105](https://github.com/de-bias/debiasR/pull/105)); `_targets.R` stops on
any other version.

Adjusted flows are aggregated to origin totals and compared, per day, with the
Census commuter total of each municipality. This is an origin-margin fit, not
an origin-destination fit. Methods marked `*` (raking ratio and selection rate)
are fitted to the same Census totals they are scored against, so their fit is
in-sample. The selection rate's penetration input is set by
`selection_penetration` in `_targets.R`: `"in_sample"` (MPD outflow / Census
commuters, the default) or `"residents"` (MITMA residents / Census residents).

The analyzed period is Monday, March 6, 2023 through Sunday, March 12, 2023.
Downloaded source data and the `targets` object store are not committed.

## Corrections (19 December 2026)

The results shown in Tartu in June 2026 contained errors that have been fixed:
origin totals were compared with the one-day benchmark after summing seven
days; the selection rate was calibrated against a table holding only
within-municipality trips; MITMA residents of large municipalities, coded by
district, were not matched to their municipality; and the activity-filter
slides showed outdated figures. The multilevel model is no longer part of the
level comparison. See the "Corrections" slide and the pull request that
introduced these changes for details and old-versus-new numbers.

## License

Unless otherwise noted, this repository is licensed under
[CC BY 4.0](LICENSE.md).
