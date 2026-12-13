library(tidyverse)
library(fpp3)

dir.create("figures", showWarnings = FALSE)
dir.create("results", showWarnings = FALSE)
fill_na <- function(v) approx(seq_along(v), v, xout = seq_along(v), rule = 2)$y

# data
raw <- read_csv("data/cpi_motor_insurance.csv", skip = 11, show_col_types = FALSE)

ins <- raw |>
  select(Year, Jan:Dec) |>
  pivot_longer(Jan:Dec, names_to = "mon", values_to = "cpi_raw") |>
  mutate(Month = yearmonth(paste(Year, mon))) |>
  select(Month, cpi_raw) |>
  arrange(Month) |>
  filter(Month <= yearmonth("2026 Sep")) |>
  mutate(gap = is.na(cpi_raw),
         covid = Month %in% yearmonth(c("2020 Apr", "2020 May", "2020 Jun")),
         cpi = fill_na(if_else(covid, NA_real_, cpi_raw))) |>
  as_tsibble(index = Month)

has_gaps(ins)
sum(ins$gap)

pred <- read_csv("data/predictors_raw.csv", show_col_types = FALSE) |>
  mutate(Month = yearmonth(date)) |>
  select(-date) |>
  mutate(across(-Month, fill_na))
pred_names <- setdiff(names(pred), "Month")

# EDA
p_time <- ins |>
  autoplot(cpi_raw, color = "grey60") +
  geom_line(aes(y = cpi), color = "#1f4e79") +
  labs(title = "Motor Vehicle Insurance CPI, Jan 1990 - Sep 2026",
       subtitle = "Grey = raw (COVID refund dip), blue = adjusted series used in models",
       x = NULL, y = "Index (1982-84 = 100)") +
  theme_minimal()

p_growth <- ins |>
  mutate(g12 = 100 * (log(cpi) - lag(log(cpi), 12))) |>
  autoplot(g12) +
  geom_hline(yintercept = 0, color = "grey60") +
  labs(title = "12-Month Change in Insurance CPI", x = NULL, y = "Percent") +
  theme_minimal()

p_season <- ins |>
  mutate(dlog = 100 * difference(log(cpi))) |>
  gg_season(dlog) +
  labs(title = "Seasonal Plot: Monthly % Change", x = NULL, y = "Percent") +
  theme_minimal()

p_stl <- ins |>
  model(STL(log(cpi))) |>
  components() |>
  autoplot() +
  labs(title = "STL Decomposition of log(CPI)") +
  theme_minimal()

p_acf <- ins |>
  ACF(difference(log(cpi)), lag_max = 36) |>
  autoplot() +
  labs(title = "ACF: Monthly Log Change in Insurance CPI") +
  theme_minimal()

p_pred <- pred |>
  mutate(across(-Month, \(v) 100 * (log(v) - lag(log(v), 12)))) |>
  filter(Month >= yearmonth("1991 Jan")) |>
  pivot_longer(-Month) |>
  ggplot(aes(as.Date(Month), value)) +
  geom_hline(yintercept = 0, color = "grey60") +
  geom_line(color = "#1f4e79") +
  facet_wrap(~name, scales = "free_y", ncol = 3) +
  labs(title = "Candidate Predictors: 12-Month % Change", x = NULL, y = "Percent") +
  theme_minimal()

ggsave("figures/fig_time.png", p_time, width = 7, height = 3, dpi = 200)
ggsave("figures/fig_growth.png", p_growth, width = 7, height = 2.8, dpi = 200)
ggsave("figures/fig_season.png", p_season, width = 7, height = 3.5, dpi = 200)
ggsave("figures/fig_stl.png", p_stl, width = 7, height = 5, dpi = 200)
ggsave("figures/fig_acf.png", p_acf, width = 7, height = 2.8, dpi = 200)
ggsave("figures/fig_predictors.png", p_pred, width = 7, height = 4, dpi = 200)

# TS-CV setup (expanding, origins Jun 2018 - Mar 2026, h = 6 and 12)
H <- c(6, 12)
n <- nrow(ins)
init <- which(ins$Month == yearmonth("2018 Jun"))

ins_cv <- ins |>
  select(Month, cpi) |>
  stretch_tsibble(.init = init, .step = 1) |>
  filter(.id <= n - min(H) - init + 1)

# univariate models (slow, ~5 min)
cv_fit <- ins_cv |>
  model(rw    = RW(log(cpi) ~ drift()),
        ets   = ETS(log(cpi)),
        arima = ARIMA(log(cpi))) |>
  mutate(combo = (ets + arima) / 2)

cv_fc <- cv_fit |>
  forecast(h = max(H)) |>
  group_by(.id, .model) |>
  mutate(h = row_number()) |>
  ungroup() |>
  filter(h %in% H) |>
  mutate(i80 = hilo(cpi, 80), i95 = hilo(cpi, 95)) |>
  unpack_hilo(c(i80, i95)) |>
  as_tibble() |>
  transmute(model = .model, h, Month, mean = .mean,
            lo80 = i80_lower, hi80 = i80_upper, lo95 = i95_lower, hi95 = i95_upper)

# combo intervals from fable are off -> use avg of ets & arima bounds
fix_combo <- function(x) {
  b <- x |>
    filter(model %in% c("ets", "arima")) |>
    group_by(h, Month) |>
    summarise(across(lo80:hi95, mean), .groups = "drop")
  x |>
    filter(model == "combo") |>
    select(-(lo80:hi95)) |>
    left_join(b, by = c("h", "Month")) |>
    bind_rows(filter(x, model != "combo"))
}
cv_fc <- fix_combo(cv_fc)

# direct regression w/ predictors (like PS4 5.4)
# CPI predictors come out same day as target -> month t; VMT comes out later -> t-1
d <- ins |>
  as_tibble() |>
  left_join(pred, by = "Month") |>
  mutate(y = log(cpi),
         own12 = y - lag(y, 12),
         across(all_of(pred_names), \(v) log(v) - lag(log(v), 12), .names = "g_{.col}"))
if ("g_vmt" %in% names(d)) d <- mutate(d, g_vmt = lag(g_vmt))
reg_vars <- c("own12", paste0("g_", pred_names))

reg_fc <- function(T, h) {
  dd <- d |> mutate(z = lead(y, h) - y)
  m <- lm(reformulate(reg_vars, "z"), data = dd[1:(T - h), ])
  mu <- d$y[T] + predict(m, dd[T, ])
  s <- sigma(m)
  tibble(model = "regression", h = h, Month = d$Month[T] + h,
         mean = exp(mu),
         lo80 = exp(mu - qnorm(0.90) * s), hi80 = exp(mu + qnorm(0.90) * s),
         lo95 = exp(mu - qnorm(0.975) * s), hi95 = exp(mu + qnorm(0.975) * s))
}

reg_cv <- NULL
for (T in init:(n - min(H))) {
  for (h in H) {
    if (T + h <= n) reg_cv <- bind_rows(reg_cv, reg_fc(T, h))
  }
}

# evaluation
winkler <- function(lo, hi, y, a = 0.2) (hi - lo) + (2 / a) * ((lo - y) * (y < lo) + (y - hi) * (y > hi))

cv <- bind_rows(cv_fc, reg_cv) |>
  filter(Month <= max(ins$Month)) |>
  left_join(as_tibble(ins) |> select(Month, actual = cpi), by = "Month") |>
  mutate(err = 100 * (log(actual) - log(mean)))
saveRDS(cv, "results/cv.rds")

acc <- cv |>
  group_by(h, model) |>
  summarise(n = n(),
            RMSE = sqrt(mean(err^2)),
            MAE = mean(abs(err)),
            Cover80 = mean(actual >= lo80 & actual <= hi80),
            Cover95 = mean(actual >= lo95 & actual <= hi95),
            Winkler80 = mean(winkler(lo80, hi80, actual)),
            .groups = "drop") |>
  arrange(h, RMSE)
saveRDS(acc, "results/accuracy.rds")
acc

dm <- map_dfr(H, function(hh) {
  best <- acc |> filter(h == hh, model != "rw") |> slice_min(RMSE) |> pull(model)
  e <- cv |> filter(h == hh) |> select(Month, model, err) |> pivot_wider(names_from = model, values_from = err)
  t <- forecast::dm.test(e$rw, e[[best]], h = hh, power = 2, varestimator = "bartlett")
  tibble(h = hh, best = best, DM = unname(t$statistic), p_value = t$p.value)
})
saveRDS(dm, "results/dm.rds")
dm

p_err <- cv |>
  filter(model %in% c("rw", "arima", "combo", "regression")) |>
  ggplot(aes(as.Date(Month), err, color = model)) +
  geom_hline(yintercept = 0, color = "grey60") +
  geom_line() +
  facet_wrap(~paste0("h = ", h), ncol = 1) +
  labs(title = "Forecast Errors in the Evaluation Period", x = "Month being forecast",
       y = "Error (%)", color = NULL) +
  theme_minimal() +
  theme(legend.position = "bottom")
ggsave("figures/fig_cv_errors.png", p_err, width = 7, height = 4.5, dpi = 200)

# final forecast, full sample
fit_full <- ins |>
  model(rw    = RW(log(cpi) ~ drift()),
        ets   = ETS(log(cpi)),
        arima = ARIMA(log(cpi))) |>
  mutate(combo = (ets + arima) / 2)
saveRDS(fit_full, "results/fit_full.rds")

final <- fit_full |>
  forecast(h = max(H)) |>
  group_by(.model) |>
  mutate(h = row_number()) |>
  ungroup() |>
  filter(h %in% H) |>
  mutate(i80 = hilo(cpi, 80), i95 = hilo(cpi, 95)) |>
  unpack_hilo(c(i80, i95)) |>
  as_tibble() |>
  transmute(model = .model, h, Month, mean = .mean,
            lo80 = i80_lower, hi80 = i80_upper, lo95 = i95_lower, hi95 = i95_upper) |>
  fix_combo() |>
  bind_rows(map_dfr(H, \(h) reg_fc(n, h))) |>
  mutate(pct_change = 100 * (mean / ins$cpi[n] - 1))

pref <- acc |> filter(h == 12) |> slice_min(RMSE) |> pull(model)
saveRDS(list(final = final, pref = pref, last_cpi = ins$cpi[n]), "results/final.rds")
final |> filter(model == pref)

p_fc <- ggplot() +
  geom_line(data = filter(as_tibble(ins), Month >= yearmonth("2019 Jan")),
            aes(as.Date(Month), cpi), color = "#1f4e79") +
  geom_errorbar(data = filter(final, model == pref),
                aes(as.Date(Month), ymin = lo95, ymax = hi95), width = 40, color = "grey60") +
  geom_errorbar(data = filter(final, model == pref),
                aes(as.Date(Month), ymin = lo80, ymax = hi80), width = 40, linewidth = 1.2, color = "#D55E00") +
  geom_point(data = filter(final, model == pref), aes(as.Date(Month), mean), color = "#D55E00", size = 2.5) +
  labs(title = paste0("Forecast for Mar 2027 and Sep 2027 (", pref, ")"),
       subtitle = "Dot = forecast, thick bar = 80% interval, thin bar = 95% interval",
       x = NULL, y = "Index (1982-84 = 100)") +
  theme_minimal()
ggsave("figures/fig_forecast.png", p_fc, width = 7, height = 3.5, dpi = 200)
