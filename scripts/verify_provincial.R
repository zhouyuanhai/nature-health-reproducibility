#!/usr/bin/env Rscript

# Recalculate the manuscript correlation from the original saved predictions.
# This entry point does not fit new provincial models.
library(dplyr)

root <- Sys.getenv("REPRO_DATA_DIR", unset = file.path("data", "local"))
national <- readRDS(file.path(root, "counterfactual_reference.rds"))
provincial <- readRDS(file.path(root, "provincial_reference.rds"))
stopifnot(length(unique(provincial$provinces)) == 7L)
diseases <- national$month_data_model |>
  filter(Level == "Single_Disease") |>
  distinct(Disease = disease_EN)
stopifnot(nrow(diseases) == 22L)
national_deviations <- national$final_forecast_results_raw |>
  semi_join(diseases, by = "Disease") |>
  group_by(Disease) |>
  summarise(national = 100 * (sum(Observed) / sum(Predicted_Baseline) - 1), .groups = "drop")
provincial_deviations <- provincial$forecasts |>
  semi_join(diseases, by = "Disease") |>
  group_by(Disease) |>
  summarise(provincial = 100 * (sum(Observed_8prov) / sum(Predicted_Baseline_8prov) - 1), .groups = "drop")
comparison <- inner_join(national_deviations, provincial_deviations, by = "Disease")
stopifnot(nrow(comparison) == 22L, all(is.finite(comparison$national)), all(is.finite(comparison$provincial)))
test <- cor.test(comparison$national, comparison$provincial, method = "spearman", exact = FALSE)
print(test)
dir.create("outputs", showWarnings = FALSE)
write.csv(comparison, file.path("outputs", "provincial_cumulative_deviations_reference.csv"), row.names = FALSE)
write.csv(data.frame(diseases = nrow(comparison), rho = unname(test$estimate), p_value = test$p.value),
          file.path("outputs", "provincial_spearman_reference.csv"), row.names = FALSE)
if (round(unname(test$estimate), 3) != 0.946) warning("The reproduced correlation differs at three decimal places.")
