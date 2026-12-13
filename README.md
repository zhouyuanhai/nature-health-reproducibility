# China Class B infectious disease surveillance reproduction

This R project regenerates the main figure panels for the study of Class B notifiable infectious diseases in mainland China, 2005–2024. It starts from the authors' prepared surveillance inputs, a GBD 2021 export, and a Joinpoint AAPC export. Figure 3 panels are exported separately for assembly. Supplementary analyses are outside the main-figure workflow except for the cached seven-province correlation check.

## 1. Set up

1. Open a terminal in the repository root. Commands below work from that directory.
2. The repository includes the analysis-ready surveillance tables, GBD figure source data, Joinpoint export and saved forecast outputs under `data/local/`. See the [data inventory](data/README.md) for the external map inputs used for Figure 1. A separate input directory can be supplied using the `REPRO_DATA_DIR` environment variable.
3. Install R and the figure dependencies. The local verification environment used R 4.5.0 on macOS arm64. See [software versions](ENVIRONMENT.md) for packages and the optional TensorFlow environment.

```sh
Rscript --vanilla install_dependencies.R
```

## 2. Reproduce the main figures

```sh
Rscript --vanilla run.R bundled
```

This generates Figures 2–5 using the files in the repository. To run one figure, pass its number, for example `Rscript --vanilla run.R 5`. After obtaining the map inputs described in the data inventory, use `Rscript --vanilla run.R all` to generate every figure. Outputs are written to `outputs/`.

| Manuscript figure | Analysis inputs | Output |
| --- | --- | --- |
| 1. Reported incidence and spatial clustering | Combined Class A and B regional rates and external map geometry | `figure1_maps.pdf` |
| 2. Disease rankings and changes in reported incidence | Regional rates, national rows | `figure2_rank_changes.tiff` |
| 3A–B. National incidence and mortality rates | National annual surveillance | `figure3a_incidence.pdf`, `figure3b_mortality.pdf` |
| 3C. Average annual percent changes | Saved Joinpoint incidence AAPC export | `figure3c_aapc.pdf` |
| 4. GBD age-specific prevalence and DALY rates | Bundled figure source data from the GBD 2021 China estimates | `figure4_gbd_age.pdf` (also generates `gbd_sex_trends.pdf`) |
| 5. National counterfactual predictions and deviations | Saved national forecasts and observations | `figure5_counterfactual_reference.pdf`, `phase_deviations_reference.csv`, `manuscript_checks_reference.csv` |

Figure 3C starts from the Joinpoint estimates produced in the original analysis. The input rates for Joinpoint are also supplied. The R command recreates the plot from the export. Figures can differ in font rendering across systems.

## 3. Refit the Figure 5 models

The default Figure 5 command redraws the figure and recalculates reported deviations from the original saved monthly model outputs. For an independent rerun from the supplied national monthly counts, install the extra R packages and create a Python environment for TensorFlow and Keras.

```sh
Rscript --vanilla install_dependencies.R --refit
python3 -m venv .venv
.venv/bin/python -m pip install -r requirements-refit.txt
RETICULATE_PYTHON="$PWD/.venv/bin/python" Rscript --vanilla run.R 5 --refit
```

Use Python 3.9–3.12 with a platform that provides a TensorFlow 2.19.1 wheel. The code evaluates seasonal naïve, ETS, SARIMA, TBATS, BSTS and SARIMA–LSTM (`Hybrid`) for 22 disease categories, five transmission groups and the overall series. Training uses 2005–2014, model selection uses 2015–2019, and selected models are refitted on 2005–2019 for forecasts through 2024. Relative deviations use the sum of observed counts minus the sum of predicted counts, divided by the sum of predicted counts. The second phase starts in February 2023, so January 2023 is omitted from phase comparisons.

The refit command can take substantial time on CPU. It writes `model_selection.csv`, `monthly_counterfactual_refit.csv`, `figure5_counterfactual_refit.pdf` and an independent comparison with the manuscript values. Numerical optimizers, Bayesian sampling and TensorFlow can produce differences across software or hardware environments. The reference run provides the values from the original analysis.

Local verification regenerated all main figure outputs and completed a fresh single-series model check for AIDS: all six candidates were evaluated, seasonal naïve was selected, and the 60-month forecast was written. A full fresh refit of all 28 series has yet to be verified.

## 4. Verify the reported numbers

```sh
Rscript --vanilla scripts/verify_provincial.R
Rscript --vanilla scripts/verify_counts.R
```

- The reference Figure 5 run reproduces overall deviations of −15.21%, +4.27% and +11.22% in the two phases and calendar year 2024, respectively. It reproduces vector-borne deviations of −89.65% and +120.11% across the two phases.
- The provincial check recalculates Spearman's `rho = 0.9457933` across the 22 diseases from the saved national and pooled seven-province predictions. It does not refit the provincial models.
- **Annual totals:** The 22 included categories have 60,496,673 reported cases and 355,672 reported deaths in the available annual records, corresponding to approximately 60.5 million cases and 356,000 deaths in the manuscript. Four case counts and five death counts are missing from the annual table. The independently compiled monthly model input has 73,209,901 reported cases and 349,715 reported deaths. The script records the two sources separately in `outputs/case_death_total_audit.csv`.
- **Figure 1 aggregate definition:** The incidence and spatial analyses use the supplied `Total` rates for Class A and B diseases combined as a proxy for overall Class B incidence. Disease-specific and counterfactual analyses cover 22 included Class B categories. The 2024 national rates are 239.19 per 100,000 for the combined indicator and 208.27 per 100,000 for the sum over the 22 categories. See `outputs/map_total_rate_audit.csv` for the region-by-year comparisons.
