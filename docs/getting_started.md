
# objective
Our goal in this repo is to create a reproducible R pipeline that will be the statistical workflow for a ecological paper currently titled: `Anthropogenic disturbance triggers facilitation by ecosystem engineers`. THe current rough draft abstract is as follows:

Facilitative interactions among species are increasingly recognized as key forces in shaping community assemblage and biodiversity in natural ecosystems. However, we know little about how anthropogenic disturbances affect facilitative interactions between species. Here, we show that mowing activates a cryptic facilitation between ecosystem-engineering ants (Lasius spp.) and a ground-nesting bird (Anas zonorhyncha) in temperate grasslands of northeastern China. Using a field experiment manipulating mowing regime and ant-mound vegetation structure, we found that mowing failed to exert significant negative effects on bird abundance, but only in the presence of ant-mound vegetation. Birds selectively nested on ant mounds in the mowed grasslands, but showed no mound preference in the unmowed grasslands. Mechanistically, while mowing reduced vegetation cover by 17% and elevated nest predation risk by 89%, ant mounds sustained locally complex vegetation that reduced predation rates by 36% relative to surrounding patches, an effect absent in unmowed grasslands where background vegetation already provided adequate refuge. These findings demonstrate that anthropogenic habitat simplification can trigger facilitative interactions by rendering engineer-created microhabitats indispensable. As land use continues to simplify ecosystems globally, engineer-mediated facilitation may be a critical but underappreciated mechanism sustaining species coexistence and biodiversity under environmental change.

You can find the entire text (without figures) in `docs/current_manuscript_text.md`. note that this is a SUPER rough draft.  did not write this. the lead author did. somethings might be right...somethings wrong...somethings could be a place holder text that needs to be totally rewritten. the goal is to give you an understand of the scopes of this project.

We need to create a pipeline that will clean and model the data and then create a quarto website to share the statistical results back to the team. The pipeline should probably use the `targets` R package since this project is entirely R. The quarto website DOES NOT need to be a component of the pipeline, it can just take outputs of the pipeline and display them if that makes more sense. At the end of the day, this will be hosted on github. the website should contain bascially a landing page giving a pithy yet effective understanding of the approach we used and then a methods and results section rewritten to reflect our work. it shoud cite things when needed (including R packages).

The repo needs to be well structured and organize. there needs to be documentation thats not overly verbose but actually descriptive and helpful while being pithy.

I have started work on analyzing the data within `scripts`in here there is roughly one script per figure in the manuscript. Each script header references the specific figure numbering in the manuscript `docs/current_manuscript_text.md` along with the title of the figure. This should help understanding which script goes to which figure. In addition, I have left comments throughout all the scripts. Importantly, I have left ideas and next steps/issues at the top of each script. You should read carefully through all of them. together we will plan out tasks that are 1) bitesized and reasonably sized to not overwhelm an agent, 2) that are actually needed, and 3) that will help us get to the end goal. When planning out the tasks, lets think of it in terms of PRs going into a github repo. I will want to do the PR merging and all, I just want you to make local changes. 

If you have questions, please let me know. 

# rolling list of standards/expectations/desires for this repo
- we need to standardize plotting and modeling and data handling functions that we can reasonably do
- we need to use configurations for consistency across figures including:
    - colors used for specific categorical variables (e.g. mowed vs unmowed needs to be the same color)
    - point sizes used to show raw data and marginal means
    - x and y labels for common variable names
- we need to use `targets` to ensure reproducible workflow as possible
- code and script storage needs to be modularized within reason
- plot sizes need to be sized approrpirately for submission to a scientific article. this includes that label text and points are all easily visually distugishable and identifible. 
- the final code and data need to be easily understand by humans. that means data raw and processed in neat orderly subdirectories. for code, that means modularized and easy to understand functions and processes.
- we need strong documentation within `docs\` that is as pithy as possible yet also hyper effective in introducing the project to newcomers
- the project analysis will need to be done in `targets` however we will use github actions and quarto to host a website on github for code viewers to lookthrough. this website should be impactful and effective and pithy. 
- objects stored in R need to have pithy yet highly effective and descriptive names to aid readers to understand the code base


- for the `mowing` variable: unmowed should always be first followed by mowed
- for the `ant_mound` variables: on value should always be first followed by off
- all continuous axises need to start at 0 unless its logical to not. We should avoid misleading the read with highly specific limits the the data at hand, there can be exceptions but it needs to be logical and supported with facts
- legend titles need to be reader friendly (e.g. not snakecase). legend titles can be removed if its obviously what the lgened represents
- all axis labels, graph titles and all should be done in all lower case. no title case, no cpatilizing every word

- all models also need a table to give model summaries (e.g. r^2,estimates, p-value, t-values, etc). if necessary (like in the tweedie distribution) the power values should also be included

## shared r utilities

Shared project settings and reusable helpers live in `src/`.

- `src/utils/config.R` sets factor order, reader-friendly labels, colors, and plot sizing.
- `src/utils/plot_utils.R` provides the standard theme, scales, raw points, marginal means, and y-axis helpers.
- `src/utils/model_utils.R` provides model fitting, diagnostics, marginal means, coefficient tables, and model overviews.

## analyses and manuscript figures

The script names describe their subjects; figure numbers below refer to the current
draft and may change. Run scripts from the repository root.

| Draft figure | Script |
| --- | --- |
| 1: study system and hypothesis | Photos and conceptual illustration; no analysis script |
| 2: bird and nest abundance and distribution | [`ant_bird_nest_interactions.R`](../scripts/ant_bird_nest_interactions.R) |
| 3: nest predation | [`nest_predation_rates.R`](../scripts/nest_predation_rates.R) |
| 4: habitat structure | [`habitat_structure.R`](../scripts/habitat_structure.R) |
| S1: initial plant conditions | [`initial_plant_conditions.R`](../scripts/supplementary_figures/initial_plant_conditions.R) |
| S2: ant-mound abundance | [`ant_mound_abundance.R`](../scripts/supplementary_figures/ant_mound_abundance.R) |
| S3: soil bulk density and pH | [`soil_bulk_density_ph.R`](../scripts/supplementary_figures/soil_bulk_density_ph.R) |
| S4: soil moisture, nutrients and temperature | [`soil_moisture_nutrients_temperature.R`](../scripts/supplementary_figures/soil_moisture_nutrients_temperature.R) |

Analysis functions are organized by subject in `src/analyses/`; supplementary
analyses share their soil and plotting helpers rather than duplicating them.

Run plotting regression checks from the repository root with `Rscript tests/test_plotting.R`.
The figure analyses are provisional: the unmowed available soil nitrogen model
currently reports a non-positive-definite Hessian and needs statistical review.
Three nest-proportion observations are missing because no nests were recorded;
they are excluded from that panel.


