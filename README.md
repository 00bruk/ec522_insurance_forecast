# Commit or Gamble? Forecasting Car Insurance Prices

EC 522 forecasting project - Bruk Esayas. Forecasting the U.S. CPI for motor vehicle insurance 6 and 12 months ahead.

## Files
- data/cpi_motor_insurance.csv: target, downloaded from data.bls.gov (series CUUR0000SETE)
- data/predictors_raw.csv: the six predictors from FRED ( 01_get_data.R)
- 01_get_data.R: pulls the predictors from FRED 
- 02_analysis.R: cleans the data, makes the figures, runs the TS-CV and the final forecast, and saves everything to figures/ and results/
- report.qmd / report.pdf: the report

## How to run
1. Install the packages: install.packages(c("tidyverse", "fpp3", "forecast", "knitr", "fredr"))
2. Run the analysis: Rscript 02_analysis.R (takes about 5-10 min)
3. Render the report: quarto render report.qmd

You don't need to run 01_get_data.R, since the predictor data is already saved in data/.