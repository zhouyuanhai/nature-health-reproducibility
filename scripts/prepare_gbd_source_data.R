#!/usr/bin/env Rscript

# Extract the estimates used in the paper's GBD figure code from a local IHME export.
# Usage: Rscript --vanilla scripts/prepare_gbd_source_data.R <source.csv[.gz]> <output.csv>
library(data.table)

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2L || file.exists(args[2])) {
  stop("Supply a local GBD CSV or CSV.gz and a new output file.", call. = FALSE)
}
columns <- c("cause_name", "measure_name", "location_name", "metric_name",
             "sex_name", "age_name", "year", "val", "lower", "upper")
gbd <- fread(args[1], select = columns)
causes <- c("Acute hepatitis A", "Acute hepatitis B", "Acute hepatitis C",
            "Acute hepatitis E", "HIV/AIDS", "Measles", "Rabies", "Dengue",
            "Typhoid fever", "Paratyphoid fever", "Pertussis",
            "Gonococcal infection", "Syphilis", "Malaria")
measures <- c("Prevalence", "DALYs (Disability-Adjusted Life Years)")
age_bands <- c("0-14 years", "15-49 years", "50-69 years", "70+ years")
gbd <- gbd[location_name == "China" & cause_name %in% causes & measure_name %in% measures]
age_panel <- gbd[year == 2019L & sex_name == "Both" & metric_name == "Rate" & age_name %in% age_bands]
trend_panel <- gbd[year %in% 2005:2019 & sex_name %in% c("Male", "Female") &
                     ((metric_name == "Number" & age_name == "All ages") |
                        (metric_name == "Rate" & age_name == "Age-standardized"))]
source_data <- rbind(age_panel, trend_panel)
stopifnot(nrow(age_panel) == 112L, nrow(trend_panel) == 1680L,
          !anyDuplicated(source_data[, columns[1:7], with = FALSE]))
fwrite(source_data, args[2])
message(nrow(source_data), " figure source-data rows written: ", args[2])
