#!/usr/bin/env Rscript

args <- commandArgs(trailingOnly = TRUE)
if (length(args) && !identical(args, "--refit")) stop("Usage: Rscript install_dependencies.R [--refit]")
cran <- unname(getOption("repos")["CRAN"])
if (!length(cran) || is.na(cran) || cran == "@CRAN@") {
  options(repos = c(CRAN = "https://cloud.r-project.org"))
}
packages <- c(
  "tidyverse", "sf", "spdep", "ggspatial", "classInt", "patchwork",
  "ggbump", "ggtext", "RColorBrewer", "circlize", "ggalluvial",
  "data.table", "R.utils", "cowplot", "scales"
)
if ("--refit" %in% args) packages <- c(packages, "forecast", "bsts", "keras3", "reticulate", "zoo")
missing <- packages[!vapply(packages, requireNamespace, quietly = TRUE, FUN.VALUE = logical(1))]
if (length(missing)) install.packages(missing)
if (!requireNamespace("ComplexHeatmap", quietly = TRUE)) {
  if (!requireNamespace("BiocManager", quietly = TRUE)) install.packages("BiocManager")
  BiocManager::install("ComplexHeatmap", ask = FALSE, update = FALSE)
}
failed <- c(packages, "ComplexHeatmap")
failed <- failed[!vapply(failed, requireNamespace, quietly = TRUE, FUN.VALUE = logical(1))]
if (length(failed)) stop("Packages unavailable after installation: ", paste(failed, collapse = ", "))
