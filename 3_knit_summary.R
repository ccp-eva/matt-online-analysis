#!/usr/bin/Rscript
library(rmarkdown)
rmarkdown::render("summary.Rmd", "pdf_document", clean=FALSE)
