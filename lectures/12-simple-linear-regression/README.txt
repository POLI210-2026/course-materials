POLI 210 — Seminar 12: Simple linear regression
December 2, 2026

Student materials:
https://poli210-2026.github.io/course-materials/meetings/12-simple-linear-regression/

Download seminar12-demo.zip and extract it. Open poli210-seminar12.Rproj
in RStudio, then regression-demo.qmd. Run setup and subsequent sections in order.
The ZIP contains the two data files, provenance, and required R/setup.R helper.
Downloading only the QMD is insufficient without these companion files.
Install dplyr, ggplot2, knitr, rmarkdown if needed.
The HTML shows saved results; it does not run R in the browser.

Editable slide sources use R/figures.R, R/setup.R, data/, slides.scss,
typst-show.typ, and math-fonts.html. Rebuild from this folder with:
  quarto render regression-slides.qmd --to revealjs
  quarto render regression-slides.qmd --to typst
  quarto render regression-demo.qmd --to html

B5 is distributed separately in private assignment repositories.
Due December 9, 2026, at 1:30 p.m. Pacific.
