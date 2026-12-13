# Analysis inputs

The repository includes the surveillance tables, Joinpoint files and model outputs listed below. Place the external inputs for Figures 1 and 4 under `data/local/`. The `REPRO_DATA_DIR` variable can point to an alternative directory containing the same layout. [SHA-256 checksums](SHA256SUMS.txt) identify the bundled files.

| File relative to the input directory | Contents and units | Source and use |
| --- | --- | --- |
| `regional_rates_2005_2019_2024.csv` | 2,400 rows. Chinese and English region and disease labels, calendar year (`time`), reported incidence and mortality rates per 100,000 population. Includes a national series and `Total` rows. | Authors' prepared analysis table from surveillance sources. Figures 1 and 2. |
| `national_annual_2005_2024.csv` | 480 national disease-year rows, with reported cases (`Incidence`), deaths (`Death`) and rates per 100,000 population. Blank counts are missing; the plotting script uses the rate fields. | Authors' prepared annual surveillance input. Figures 3A–B. |
| `national_monthly_2005_2024.csv` | 5,760 national disease-month rows. `time` is the first day of the month. `incidence` and `mortality` are counts. The file contains zeros and no blank count cells. | Authors' prepared monthly surveillance input. Figure 5 refit. |
| `joinpoint/annual_rate_input.csv` | 480 disease-year incidence rates per 100,000 population. | Analytic input to the original Joinpoint run. |
| `joinpoint/incidence_aapc.tsv` | Joinpoint export with full-range and subperiod AAPCs, confidence limits and significance information. The plot uses the Full Range estimates. | Original model output used for Figure 3C. |
| `gbd_china.csv` or `gbd_china.csv.gz` | External GBD 2021 export. Fields specify cause, measure, geography, sex, age, metric, year, point estimate (`val`) and uncertainty bounds (`lower`, `upper`). | Obtain from IHME as described below. |
| `maps/china_provinces.{shp,shx,dbf,prj}`, `maps/china_full.geojson` | External province geometry, join attributes, coordinate reference and outline layer. Keep the four shapefile components together. | Geometries used in Figure 1. Contact the corresponding author to enquire about access to the exact inputs and applicable terms. |
| `counterfactual_reference.rds` | Three tables extracted from the original saved national model run: observed monthly series, validation predictions, and unrounded 2020–2024 baseline predictions with 95% prediction intervals. | Figure 5 reference reproduction and numerical checks. This file contains results, not fitted model objects. |
| `provincial_reference.rds` | Pooled observed counts and predictions from the saved seven-province analysis, with the province names. | Reference verification of the Spearman correlation across diseases. |

The three surveillance CSVs and the Joinpoint exports retain their supplied values. The two national inputs contain 24 categories. Scripts exclude schistosomiasis and neonatal tetanus to analyse the 22 included categories. The upstream derivation of each table from surveillance releases, including the treatment of zero reports, is outside this figure package.

The project script that prepares the regional rate CSV fills missing region–year–disease combinations with zero rates and carries the source workbook's aggregate entries through as `Total`. Individual zero cells therefore need provenance checks before being interpreted as observed zero rates. Figure 1 uses the aggregate rows for Class A and B diseases combined, a proxy for overall Class B incidence used in the spatial analysis.

## Data access and citation

- **Surveillance.** The study combines China Public Health Science Data Center data for 2005–2020, China Health Statistical Yearbooks for later annual data and official surveillance reports for later monthly data. The bundled tables are the prepared aggregate inputs used for analysis. Annual and monthly counts have distinct source series.
- **GBD 2021.** The original download is obtained directly from the [IHME GBD Results Tool](https://ghdx.healthdata.org/gbd-results-tool) under the [IHME non-commercial user agreement](https://www.healthdata.org/data-tools-practices/data-practices/ihme-free-charge-non-commercial-user-agreement). Source: Institute for Health Metrics and Evaluation. Used with permission. All rights reserved.
- **Map data.** The exact geometry files are external inputs. Their redistribution conditions have yet to be established. Coordinate and attribute versions can affect the spatial analysis.
- **Joinpoint.** The AAPC table is a saved output from the [NCI Joinpoint Regression Program](https://surveillance.cancer.gov/joinpoint/). The manuscript cites version 4.3.1. Exact settings or a Joinpoint session file are needed to independently refit that analysis.
- **Model results.** The RDS files are derived outputs. The national model can be refitted with the monthly input. The supplemental robustness check in this package uses the saved predictions.

### GBD Results Tool selection for Figure 4

- Release and context: GBD 2021, cause of death or injury and disease estimates (cause-based results), China.
- Measures: Prevalence and DALYs (Disability-Adjusted Life Years). Metrics: Rate and Number.
- Years: 2005–2019. Sexes: Both, Female and Male.
- Ages: 0–14, 15–49, 50–69 and 70+ years, All ages and Age-standardized.
- Causes: Acute hepatitis A, Acute hepatitis B, Acute hepatitis C, Acute hepatitis E, HIV/AIDS, Measles, Rabies, Dengue, Typhoid fever, Paratyphoid fever, Pertussis, Gonococcal infection, Syphilis and Malaria.

Export the results as a CSV with the field names listed above and save it as `data/local/gbd_china.csv` (or `gbd_china.csv.gz` if compressed). Figure 4 uses 2019 rates for both sexes in the four age bands. The additional sex-specific trend output uses all-age counts and age-standardized rates for 2005–2019.
