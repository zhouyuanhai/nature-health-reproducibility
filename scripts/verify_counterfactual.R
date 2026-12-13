library(dplyr)

result_file <- if (refit) output_file("counterfactual_refit.rds") else input_file("counterfactual_reference.rds")
forecasts <- readRDS(result_file)$final_forecast_results_raw

expected <- tibble::tribble(
  ~Disease,             ~period,    ~manuscript_percent,
  "Total_Class_B_NIDs", "2020–2022", -15.21,
  "Total_Class_B_NIDs", "2023–2024",   4.27,
  "Total_Class_B_NIDs", "2024",       11.22,
  "Vector-borne",       "2020–2022", -89.65,
  "Vector-borne",       "2023–2024", 120.11
)

periods <- tibble::tribble(
  ~period,      ~start,       ~end,
  "2020–2022",  "2020-01-01", "2022-12-01",
  "2023–2024",  "2023-02-01", "2024-12-01",
  "2024",       "2024-01-01", "2024-12-01"
)

summaries <- lapply(seq_len(nrow(periods)), function(i) {
  start <- as.Date(periods$start[i])
  end <- as.Date(periods$end[i])
  forecasts |>
    filter(Date >= start, Date <= end) |>
    group_by(Disease) |>
    summarise(
      months = n(),
      observed = sum(Observed),
      expected = sum(Predicted_Baseline),
      .groups = "drop"
    ) |>
    mutate(
      period = periods$period[i],
      complete = months == length(seq(start, end, by = "month")),
      reproduced_percent = if_else(complete & expected > 0, 100 * (observed - expected) / expected, NA_real_)
    )
}) |> bind_rows()

comparison <- expected |>
  left_join(summaries, by = c("Disease", "period")) |>
  mutate(difference_pp = reproduced_percent - manuscript_percent,
         matches_at_2dp = round(reproduced_percent, 2) == manuscript_percent)

suffix <- if (refit) "refit" else "reference"
write.csv(summaries, output_file(paste0("phase_deviations_", suffix, ".csv")), row.names = FALSE)
write.csv(comparison, output_file(paste0("manuscript_checks_", suffix, ".csv")), row.names = FALSE)
print(as.data.frame(comparison[c("Disease", "period", "manuscript_percent", "reproduced_percent", "matches_at_2dp")]),
      row.names = FALSE)
if (!isTRUE(all(comparison$matches_at_2dp))) {
  warning("One or more check values differ at two decimal places. See the comparison CSV.", call. = FALSE)
}
