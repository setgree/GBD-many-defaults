# GBD default optimization

Five-arm online experiment testing plant-based food defaults at catered events: a control menu, a pre-selected plant-based option, a pre-checked opt-out checkbox, and pre-selected options with inclusivity or environmental framings. Co-primary outcomes are plant-based uptake (against pre-registered minimum effects) and dissatisfaction (against pre-registered ceilings).

**Authors:** Seth Ariel Green & Maya Mathur (Quantitative Sciences Unit, Stanford University), Kenjin Chang (Greener by Default), Natalia Lawrence (University of Exeter)

- `GBD-defaults.Rmd` — the paper, running on the main-study data
- `materials/pre-analysis-plan/GBD-defaults-PAP.Rmd` — the pre-analysis plan, including power analyses, running on simulated data
- `data/` — codebook, the de-identified main-study data (collected November 2026), and the simulated dataset; raw exports with Prolific IDs stay in `data/private/`, which is not committed
- `materials/survey-materials/` — the Qualtrics survey file
- `scripts-and-functions/` — de-identification, data loading, simulation, and shared helpers
- `results/` — knitted documents and figures

Run `./run.sh` to rebuild everything from source.
