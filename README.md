# Forecasting the Motor Vehicle Insurance CPI

EC 522 forecasting project (Bruk Esayas). Forecasts the U.S. CPI for motor vehicle insurance 6 and 12 months ahead.

## Files
- `data/cpi_motor_insurance.csv`: target, downloaded from data.bls.gov (series CUUR0000SETE)
- `data/predictors_raw.csv`: predictors from FRED (made by `01_get_data.R`)
- `01_get_data.R`: pulls predictors from FRED (only needed once; needs a FRED API key)
- `02_analysis.R`: cleaning, figures, TS-CV, evaluation, final forecast; saves to `figures/` and `results/`
- `report.qmd` / `report.pdf`: the report

## How to run
1. Install packages: `install.packages(c("tidyverse", "fpp3", "forecast", "knitr", "fredr"))`
2. (Optional) Re-pull predictors: set `FRED_API_KEY` in your terminal, then `Rscript 01_get_data.R`. The saved CSV is already in `data/`, so you can skip this.
3. `Rscript 02_analysis.R` (takes ~5-10 min)
4. `quarto render report.qmd`
