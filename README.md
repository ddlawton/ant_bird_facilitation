# Ant–bird facilitation under mowing

Ant mounds can support taller vegetation than the surrounding grassland. This
project asks whether that vegetation provides a refuge for ground-nesting
eastern spot-billed ducks when meadows are mown.

In a field experiment in northeastern China, mowing and the removal of mound
vegetation were crossed in six blocks. The study examines duck and nest
abundance, use of mounds, vegetation structure, artificial-nest predation,
and soil properties. The goal is to understand how mowing and mound vegetation
together affect birds and their habitat, and what this may mean for grassland
management.

## Explore the study

The [study website](https://ddlawton.github.io/ant_bird_facilitation/) brings
together the study overview, methods, results, figures and tables. Supporting
results include soil properties, ant-mound abundance, replication and model
checks. The site also describes limitations and provides downloadable
comparisons.

## Run the analysis

You need [R 4.6.1](https://cran.r-project.org/) and
[Quarto](https://quarto.org/docs/get-started/). Clone the repository and run
these commands in a terminal from its root directory:

```sh
git clone https://github.com/ddlawton/ant_bird_facilitation.git
cd ant_bird_facilitation
Rscript -e 'renv::restore()'
Rscript -e 'targets::tar_make()'
quarto render website
```

`renv::restore()` installs the project’s R packages from `renv.lock`; the first
run may take a while and some systems may need additional system libraries.
`targets::tar_make()` runs the analysis using the workbook in `data/raw/`. It
saves figures and tables to `website/generated/`. Open
`website/_site/index.html` to view the rendered site locally. Rendering locally
does not publish the site.

On later runs, `targets` rebuilds steps affected by changes to the data or code.
Run the analysis before rendering so the website uses up-to-date results.

## Understand the code

Start with [`_targets.R`](_targets.R), which connects the analysis steps:

**Field workbook → data checks → plot summaries → models and comparisons →
figures and tables → website**

| Path | Contents |
| --- | --- |
| [`data/raw/`](data/raw/) | Field workbook |
| [`src/data/`](src/data/) | Import, checks and plot-level summaries |
| [`src/models/`](src/models/) | Models, comparisons and figure letters |
| [`src/figures/`](src/figures/) | Figure code |
| [`src/config.R`](src/config.R) | Treatment order and figure settings |
| [`src/tables.R`](src/tables.R) | Supporting summary tables |
| [`website/`](website/) | Quarto pages that use the generated results |
| [`tests/`](tests/) | Checks for the analysis and website |

For example, after running the pipeline, inspect the bird comparisons in R:

```r
targets::tar_read(bird_comparisons)
```

See [Getting started](docs/getting_started.md) for the workbook, analysis
terms, where to make changes and questions still to confirm with the field
team.

## Checks and publishing

Run these commands from the repository root:

```sh
Rscript tests/lint.R           # code style
Rscript tests/run_all.R        # analysis checks, after tar_make()
Rscript tests/test_website.R   # website checks, after rendering
```

To run lint before commits and the analysis checks before pushes, enable the
optional Git hooks once per clone:

```sh
git config core.hooksPath .githooks
```

GitHub Actions checks pull requests without publishing them. Pushes to `main`
also publish the website when GitHub Pages is configured to use GitHub Actions.
