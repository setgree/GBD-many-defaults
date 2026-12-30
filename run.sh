#!/bin/bash
set -ex

# Rebuild the paper and the PAP from source. Knitted documents land in
# ./results; figures are written to ./results/figures by the manuscript's
# own chunks.

mkdir -p results/figures

# Sweep any stray knit outputs at the repo root into results/ BEFORE
# rendering (interactive RStudio knits drop .docx/.html next to the Rmd;
# sweeping first means fresh renders below always win). Working documents
# live in materials/, so anything at root is output.
find . -maxdepth 1 \( -name "*.docx" -o -name "*.html" \) -exec mv {} results/ \;

Rscript -e "rmarkdown::render('./materials/pre-analysis-plan/GBD-defaults-PAP.Rmd', output_dir = './results', knit_root_dir = getwd(), clean = T)"
Rscript ./scripts-and-functions/flow-diagram.R  # Figure 1 -> results/figures/fig-1.png
Rscript ./scripts-and-functions/arm-screens.R   # Figure 2 -> results/figures/fig-2.png
Rscript ./scripts-and-functions/results-figures.R  # Figures 3 and 4 -> results/figures/fig-3.png, fig-4.png
Rscript ./materials/free-text-coding/combine-codes.R  # coded free-text comments (Table 5, supplement) -> materials/free-text-coding/coded.csv
Rscript -e "rmarkdown::render('./GBD-defaults.Rmd', output_dir = './results', clean = T)"
Rscript -e "rmarkdown::render('./materials/free-text-coding/free-text-supplement.Rmd', output_dir = './results', knit_root_dir = getwd(), clean = T)"

# Tidy + sort the bibliography (bibtex-tidy wants the file before the flags)
bibtex-tidy ./GBD-defaults.bib --curly --numeric --tab --align=13 --sort=key --duplicates=key --enclosing-braces=title --no-escape --modify
