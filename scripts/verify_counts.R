#!/usr/bin/env Rscript

# Compare the manuscript totals with direct sums of the supplied inputs.
root <- Sys.getenv("REPRO_DATA_DIR", unset = file.path("data", "local"))
annual <- read.csv(file.path(root, "national_annual_2005_2024.csv"), fileEncoding = "UTF-8-BOM")
monthly <- read.csv(file.path(root, "national_monthly_2005_2024.csv"), fileEncoding = "UTF-8-BOM")
excluded <- c("Total", "Schistosomiasis", "Neonatal Tetanus")
annual <- subset(annual, region_EN == "National" & !disease_EN %in% excluded & time %in% 2005:2024)
monthly <- subset(monthly, region_EN == "National" & !disease_EN %in% excluded &
                    as.Date(time) >= as.Date("2005-01-01") & as.Date(time) < as.Date("2025-01-01"))
stopifnot(length(unique(annual$disease_EN)) == 22L, length(unique(monthly$disease_EN)) == 22L)
stopifnot(!anyDuplicated(annual[c("disease_EN", "time")]), !anyDuplicated(monthly[c("disease_EN", "time")]))

report <- data.frame(
  source = c("Annual figure input", "Monthly model input"),
  reported_cases = c(sum(annual$Incidence, na.rm = TRUE), sum(monthly$incidence, na.rm = TRUE)),
  reported_deaths = c(sum(annual$Death, na.rm = TRUE), sum(monthly$mortality, na.rm = TRUE)),
  missing_case_cells = c(sum(is.na(annual$Incidence)), sum(is.na(monthly$incidence))),
  missing_death_cells = c(sum(is.na(annual$Death)), sum(is.na(monthly$mortality)))
)
print(report, row.names = FALSE)
dir.create("outputs", showWarnings = FALSE)
write.csv(report, file.path("outputs", "case_death_total_audit.csv"), row.names = FALSE)
stopifnot(round(report$reported_cases[1] / 1e6, 1) == 60.5,
          round(report$reported_deaths[1], -3) == 356000)

regional <- read.csv(file.path(root, "regional_rates_2005_2019_2024.csv"), fileEncoding = "UTF-8-BOM")
rate_sum <- aggregate(incidence_rate ~ region_EN + time, subset(regional, !disease_EN %in% excluded), sum)
names(rate_sum)[3] <- "sum_of_22_rates"
total_rows <- subset(regional, disease_EN == "Total", select = c(region_EN, time, incidence_rate))
names(total_rows)[3] <- "supplied_total_rate"
rate_audit <- merge(total_rows, rate_sum, by = c("region_EN", "time"))
rate_audit$difference_per_100000 <- rate_audit$supplied_total_rate - rate_audit$sum_of_22_rates
write.csv(rate_audit, file.path("outputs", "map_total_rate_audit.csv"), row.names = FALSE)
print(subset(rate_audit, region_EN == "National"), row.names = FALSE)
