# Regional rent interpolation

The state-space model estimates regional rent relatives for a missing period such as 2018. It fits the full input span and uses the Kalman smoother to learn from rents observed before and after the gap. [Rent Estimation Framework](Rent_Estimation_Framework.pdf) describes the model.

## Run the estimation and evaluation

Run these commands from this folder with base R. Replace the CSV path with your own. The default model frequency is monthly.

```sh
Rscript R/run_ssrent.R "path/to/observed_data.csv" 2018
Rscript evaluation/evaluate.R "path/to/observed_data.csv" 2017
```

For interpolation, include observed rents on both sides of the gap for each kraj. Omit unobserved rent rows or leave their values blank. The estimation defaults to 2018 if you omit the year. For evaluation, supply a year with observed rents and keep those rows in the input CSV so the script can compare them with the estimates.

## Prepare the real-data CSV

Use a comma-separated UTF-8 file with one row per year, period, kraj and series. Use comparable regional estimates or indices from the same first-stage specification and units across kraje and years.

| Column | Contents |
| --- | --- |
| `year` | Calendar year. |
| `sub` | Period at the row's frequency. Use 1 for annual, 1–4 for quarterly and 1–12 for monthly. You can omit the column when all rows are annual. |
| `region` | Consistent kraj identifiers. Include at least two kraje. |
| `series` | One of the names below, or the exact name of a configured extra series. |
| `value` | Numeric level or index in original units. Use strictly positive values for logged series. Use a blank for an unobserved value. |
| `se` | Positive first-stage standard error on the log scale for every observed `rent` and `sale` row. Leave blank for the other rows. |
| `frequency` | Optional for single-frequency input. Use 1 for annual, 4 for quarterly or 12 for monthly. When the column is omitted, every row uses `model_frequency`. |

| Series | Real data to supply |
| --- | --- |
| `rent` | Observed first-stage regional rent levels or indices from rental listings or another comparable source. These observations anchor the estimates and supply the holdout reference. |
| `sale` | Observed first-stage regional dwelling sale-price levels or indices. |
| `indicator` | External regional housing-price indicator, such as a regional NBS index. |
| `earnings` | Regional earnings level or index. Supply a value for every fitted model period and kraj after frequency alignment. |
| `gam` | Optional regional rent levels predicted by a GAM or LOESS model. |

Supply sale prices and the indicator across the gap wherever available. If first-stage rent or sale estimates are already in logs, exponentiate them for `value` and keep their log-scale `se`. The model logs and centres each series across the available kraje in each model period. An index of 100 corresponds to zero on this log-relative scale. Series named in `no_log` are centred in their original units.

## Set the frequency and variables

Edit the settings at the top of `R/run_ssrent.R`. Both commands use these settings.

- **Single frequency.** Set `model_frequency` to `1L`, `4L` or `12L` for annual, quarterly or monthly estimates. Use `sub` at that frequency.
- **Mixed frequency.** Set `model_frequency` to the finest input frequency and give every row its own `frequency`. The model places each slower rent, sale, indicator or GAM observation at the end of its period. For example, quarterly `sub = 2` enters a monthly model in June. Supply slower measurements that can be interpreted at period end. If a rent or price is a period average, use it at the matching model frequency and prepare the faster inputs at that frequency before fitting.
- **Earnings and extra regressors.** The model repeats a slower value across the model periods it covers. For example, quarterly earnings apply to all three months of that quarter. Supply complete coverage for these series, including the first and last fitted calendar years.
- **Regions and extra variables.** Set `regions` to a vector of kraj names to fit a subset, or leave it at `NULL` to use all kraje in the model series. Add the extra series to the CSV and set the appropriate options. For example, `q_ind <- "mortgage_credit"` loads on the latent sale-price level, `g_ind <- "vacancy"` loads on the rent gap, and `regressors <- "wage2"` adds a covariate to the rent and GAM equations. To use vacancy in its original units, set `no_log <- "vacancy"`.

## Read the outputs

Both commands write to `output/` after fitting your CSV. Generated files in this folder are ignored by Git. Running the same command for the same year replaces its outputs.

- `output/rent_estimates_2018.csv` gives one estimate per model period and kraj. It includes the smoothed log rent relative, its standard error, an index and a 95% interval conditional on the fitted parameters. `rent_used` identifies where an observed rent entered the fit. `bracketed` identifies where that kraj has observed rents before and after the period.
- `output/holdout_2017.pdf` plots estimated against observed log rent relatives and reports the holdout scores. The test removes the selected year's rent observations, retains the other series and refits the model.
- `output/holdout_2017_detail.csv` includes one row per model period and kraj in the holdout year, with observed rent, its standard error, the estimation error and interval coverage where an observed rent is available.
- `output/holdout_2017_summary.csv` reports the number of scored cells, bias, RMSE, 95% interval coverage and convergence code. RMSE and bias use log-rent-relative units. Coverage allows for the measurement error of the held-out rents. `rmse_bracketed` scores the subset with observed rents on both sides of the held-out period, when available. If 2017 is the earliest observed rent year, its RMSE measures a one-sided test.
- A convergence code of 0 indicates that the optimiser converged.

For a valid holdout, rebuild any input derived from the held-out rents without those observations. If the GAM or LOESS cannot be rebuilt, drop its rows from the CSV used for evaluation.

## Run with the simulated data

If you have the monthly simulation CSV from the companion state-space project, pass its path to both commands with the default monthly settings. The input is supplied separately from this repository.

```sh
Rscript R/run_ssrent.R "path/to/simulated_long_monthly.csv" 2018
Rscript evaluation/evaluate.R "path/to/simulated_long_monthly.csv" 2021
```

The simulation has eight kraje and observed rents from 2019 through 2023. The 2018 estimates therefore use later rent observations, and the 2021 holdout has observed rents on both sides. Each command produces 96 monthly kraj rows in its estimate or detail CSV. The holdout also produces a summary CSV and PDF.

## Files to use

| File | What to change |
| --- | --- |
| Your own input CSV | Provide the observed data, standard errors and frequencies. Keep it wherever you prefer and pass its path to both commands. |
| `R/run_ssrent.R` | Set the frequency, kraje and extra variables at the top. Pass the input path and target year on the command line. |
| `R/rpackage_statespace.R` | Shared model, filter and smoother. Edit this file only to change the model specification. |
| `evaluation/evaluate.R` | Run this file with the input path and holdout year. |
| `evaluation/evaluation_report.R` | Edit this file only to change the PDF report layout. |
