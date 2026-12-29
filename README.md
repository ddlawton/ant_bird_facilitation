# Ant–bird facilitation

Does mowing make ant-mound vegetation more important to ground-nesting birds?
This repository holds the data, R pipeline and Quarto website for that study.
See [getting started](docs/getting_started.md) for the study design, data and how
to make changes.

## Run it

Install R 4.6.1 and [Quarto](https://quarto.org/docs/get-started/), then from the
repository root:

```sh
Rscript -e 'renv::restore()'        # install packages (first time)
Rscript -e 'targets::tar_make()'    # run the analysis
quarto render website               # build website/_site/index.html
```

## Find your way

| Path | What is there |
| --- | --- |
| `data/raw/` | The field workbook, the only data input |
| `_targets.R` | The whole analysis, step by step |
| `src/config.R` | Treatment order, colours, text and point sizes |
| `src/data/` | Read the workbook, check it, average to one value per plot |
| `src/models/` | Model, comparisons, figure letters |
| `src/figures/` | One file per group of figures |
| `src/tables.R`, `src/save_outputs.R` | Summary tables and file saving |
| `website/` | Page text (`.qmd`); reads results from `website/generated/` |
| `tests/` | Checks on data, statistics, figures and website |

## Checks

```sh
Rscript tests/lint.R           # code style
Rscript tests/run_all.R        # analysis (after tar_make)
Rscript tests/test_website.R   # website (after quarto render)
```

To run the first two automatically (lint on commit, analysis tests on push),
enable the hooks once per clone:

```sh
git config core.hooksPath .githooks
```

## Publishing

GitHub Actions runs all the checks on every pull request. Pushes to `main` also
publish the site (set the repository's Pages source to **GitHub Actions**).
