# Presentation meaningfully affects the efficacy of plant-based defaults: evidence from an online experiment

Seth Ariel Green, Kenjin Chang, Natalia Lawrence, and Maya B. Mathur

Data and code for a pre-registered, five-arm online experiment with 3,756 U.S. adults recruited on Prolific. Participants chose between a tofu and a chicken sandwich for a hypothetical catered lunch. The control group saw both options with neither selected; the four treatments made tofu the default by pre-selecting it, by pre-checking a box for it, or by pre-selecting it alongside an inclusivity or a sustainability message. The primary outcomes are plant-based uptake and dissatisfaction with the chosen meal. The study is registered on the AEA RCT Registry (AEARCTR-0019102).

## Reproducing the results

Run `./run.sh` from the repository root. It draws the figures and renders the paper and the pre-analysis plan to `results/`. The analyses use R 4.5.2 and the packages loaded in `scripts-and-functions/libraries.R`.

## Contents

- `GBD-defaults.Rmd`, the paper
- `materials/pre-analysis-plan/GBD-defaults-PAP.Rmd`, the pre-analysis plan, including power analyses run on simulated data
- `data/`, the de-identified survey data, Prolific's demographic export for the same participants, counts of people who left before random assignment, the simulated dataset, and the codebook (`GBD_defaults_codebook.md`)
- `materials/survey-materials/`, the Qualtrics survey files
- `scripts-and-functions/`, code for loading the data, estimating effects, and making the tables and figures
- `results/figures/`, the paper's figures

## License

Code is released under the MIT License (`LICENSE`). Data are released under CC BY 4.0 (`data/LICENSE`).
