# Getting started

## The study

Does mowing make ant-mound vegetation more important to ground-nesting birds? A
2 × 2 field experiment in northeastern China crossed mowing (unmowed, mowed)
with mound vegetation (intact, removed) in six blocks. Plots are the
experimental units; birds, nests, mound use, plant structure, artificial-nest
predation, ant mounds and soil were measured.

Setup and code layout are in the [README](../README.md).

The draft manuscript is kept locally in `docs/manuscript/`, which is not tracked
by git. It is a rough draft; the website reflects the current analyses.

## Data

One Excel workbook in `data/raw/`, with three sheets:

| Sheet | One row per | Measured |
| --- | --- | --- |
| `2015_Initial vegetation` | plot | plant cover and height before treatments |
| `2018_2019_ant-bird-nest` | plot and year | birds, nests, how many were on mounds, ant mounds |
| `2018_2019_plant_soil_predation` | plot, year and on/off mound | plant cover and height, soil, artificial nests predated |

2018 and 2019 are averaged, giving one value per plot (6 per treatment).

## How the analysis works

`_targets.R` reads top to bottom: import → check → plot means → models →
comparisons → figures and tables. `targets` reruns only what changed.

```r
targets::tar_make()                   # run
targets::tar_read(bird_comparisons)   # look at any step by name
```

| Term | Meaning |
| --- | --- |
| model | mowing × mound vegetation, with block |
| on − off | value on the mound minus value beside it; positive = higher on mounds |
| interaction | does the effect of mound vegetation differ between mowed and unmowed? |
| Holm-adjusted p | p-value corrected for testing several comparisons of one response |
| figure letters | treatments sharing a letter do not differ |

## To change something

| To change | Edit |
| --- | --- |
| colours, point or text size, treatment order | `src/config.R` |
| a figure | `src/figures/` |
| the model or comparisons | `src/models/` |
| wording on the website | `website/*.qmd` |

Then run `tar_make()` and `quarto render website`. A new workbook that breaks the
expected design or contains impossible values stops at `src/data/checks.R`.

## Open questions for the field team


- 2019 rows have no independent plot labels and are matched by row position.
- The baseline survey date (June or July 2015) needs confirmation.
- Soil temperature units are unconfirmed.

## Standards

- Standardize plotting, modelling and data handling functions where reasonable.
- Use configuration for consistent colours, point sizes and labels across figures.
- Use `targets` for reproducibility; modularize code within reason.
- Size figures for journal submission, with legible text and points.
- Keep code, data and documentation easy to understand and pithy.
- Give objects short, descriptive names.
- `mowing`: unmowed first, then mowed. `ant_mound`: on first, then off.
- Start continuous axes at 0 unless there is a logical reason not to.
- Use reader-friendly legend titles, or none if the legend is obvious.
- Write axis labels and titles in lower case.
- Report model summaries (estimates, uncertainty, p-values).
