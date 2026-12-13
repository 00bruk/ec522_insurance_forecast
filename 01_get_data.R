# Pulls predictor series from FRED and saves them to data/
# Run ONCE. Set key in terminal first (not here): export FRED_API_KEY=yourkey
# Target (motor vehicle insurance CPI) is already in data/cpi_motor_insurance.csv (BLS download)

library(tidyverse)
library(fredr)

ids <- c(
  used_cars = "CUSR0000SETA02",   # CPI used cars & trucks (SA)
  new_cars  = "CUSR0000SETA01",   # CPI new vehicles (SA)
  repair    = "CUSR0000SETD",     # CPI motor vehicle maintenance & repair (SA)
  parts     = "CUSR0000SETC",     # CPI motor vehicle parts & equipment (SA)
  medical   = "CPIMEDSL",      # CPI medical care (SA)
  vmt       = "TRFVOLUSM227SFWA"  # vehicle miles traveled (SA)
)

pred_raw <- imap(ids, \(id, nm) fredr(series_id = id,
                                      observation_start = as.Date("1988-01-01")) |>
                   select(date, value) |>
                   rename(!!nm := value)) |>
  reduce(full_join, by = "date") |>
  arrange(date)

write_csv(pred_raw, "data/predictors_raw.csv")
