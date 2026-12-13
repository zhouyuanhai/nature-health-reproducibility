# Analysis inputs

The repository includes the surveillance and GBD figure source tables, Joinpoint files and model outputs listed below. Place the external map inputs for Figure 1 under `data/local/`. The `REPRO_DATA_DIR` variable can point to an alternative directory containing the same layout. [SHA-256 checksums](SHA256SUMS.txt) identify the bundled files.

| File relative to the input directory | Contents and units | Source and use |
| --- | --- | --- |
| `regional_rates_2005_2019_2024.csv` | 2,400 rows. Chinese and English region and disease labels, calendar year (`time`), reported incidence and mortality rates per 100,000 population. Includes a national series and `Total` rows. | Authors' prepared analysis table from surveillance sources. Figures 1 and 2. |
| `national_annual_2005_2024.csv` | 480 national disease-year rows, with reported cases (`Incidence`), deaths (`Death`) and rates per 100,000 population. Blank counts are missing; the plotting script uses the rate fields. | Authors' prepared annual surveillance input. Figures 3A–B. |
| `national_monthly_2005_2024.csv` | 5,760 national disease-month rows. `time` is the first day of the month. `incidence` and `mortality` are counts. The file contains zeros and no blank count cells. | Authors' prepared monthly surveillance input. Figure 5 refit. |
| `joinpoint/annual_rate_input.csv` | 480 disease-year incidence rates per 100,000 population. | Analytic input to the original Joinpoint run. |
| `joinpoint/incidence_aapc.tsv` | Joinpoint export with full-range and subperiod AAPCs, confidence limits and significance information. The plot uses the Full Range estimates. | Original model output used for Figure 3C. |
| `gbd_figure_source_data.csv` | GBD 2021 China estimates used in the age and sex figure panels. Fields specify cause, measure, location, sex, age, metric, year, estimate (`val`) and uncertainty bounds (`lower`, `upper`). | Figure 4 and the GBD sex-specific trend figure. See the source attribution below. |
| `maps/china_provinces.{shp,shx,dbf,prj}`, `maps/china_full.geojson` | External province geometry, join attributes, coordinate reference and outline layer. Keep the four shapefile components together. | Geometries used in Figure 1. Contact the corresponding author to enquire about access to the exact inputs and applicable terms. |
| `counterfactual_reference.rds` | Three tables extracted from the original saved national model run: observed monthly series, validation predictions, and unrounded 2020–2024 baseline predictions with 95% prediction intervals. | Figure 5 reference reproduction and numerical checks. This file contains results, not fitted model objects. |
| `provincial_reference.rds` | Pooled observed counts and predictions from the saved seven-province analysis, with the province names. | Reference verification of the Spearman correlation across diseases. |
