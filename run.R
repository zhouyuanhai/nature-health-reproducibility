#!/usr/bin/env Rscript

# Run with Rscript from the repository root.
args <- commandArgs(trailingOnly = TRUE)
targets <- c("1", "2", "3", "4", "5", "bundled", "all")
if (!length(args)) args <- "bundled"
if (length(args) > 2L || !args[1] %in% targets ||
    (length(args) == 2L && (!args[1] %in% c("5", "all") || args[2] != "--refit"))) {
  stop("Usage: Rscript --vanilla run.R [1|2|3|4|5|bundled|all] [--refit]", call. = FALSE)
}
if (!file.exists("scripts/figure1.R")) stop("Run this command from the repository root.", call. = FALSE)

options(device = function(...) pdf(file = NULL, ...))
dir.create("outputs", showWarnings = FALSE)

input_root <- Sys.getenv("REPRO_DATA_DIR", unset = file.path("data", "local"))
input_file <- function(...) {
  path <- file.path(input_root, ...)
  if (!file.exists(path)) stop("Missing input: ", path, ". See data/README.md.", call. = FALSE)
  path
}
output_file <- function(filename) file.path("outputs", filename)
refit <- "--refit" %in% args

scripts <- list(
  "1" = "figure1.R",
  "2" = "figure2.R",
  "3" = c("figure3_ab.R", "figure3_c.R"),
  "4" = "figure4.R",
  "5" = c(if (refit) "fit_counterfactual.R", "figure5.R", "verify_counterfactual.R")
)
selected <- switch(args[1],
  all = unlist(scripts, use.names = FALSE),
  bundled = unlist(scripts[c("2", "3", "4", "5")], use.names = FALSE),
  scripts[[args[1]]]
)
for (script in selected) {
  message("Running ", script)
  if (script == "fit_counterfactual.R") {
    Sys.setenv(KERAS_BACKEND = "tensorflow")
    if (!requireNamespace("reticulate", quietly = TRUE) ||
        !reticulate::py_module_available("tensorflow")) {
      stop("TensorFlow is needed for the SARIMA–LSTM candidate. See README.md.", call. = FALSE)
    }
  }
  source(file.path("scripts", script), local = new.env(), encoding = "UTF-8")
}
