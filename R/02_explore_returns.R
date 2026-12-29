# Step 4: daily log returns, charts, and stationarity / clustering tests.
#
# Run from the project root (after R/01_load_to_sqlite.R):
#   Rscript R/02_explore_returns.R
#
# Outputs:
#   figures/01_price.png, 02_returns.png, 03_squared_returns.png, 04_acf.png
#   results/02_tests.csv

library(DBI)
library(RSQLite)
library(ggplot2)
library(patchwork)
library(tseries)

dir.create("figures", showWarnings = FALSE)
dir.create("results", showWarnings = FALSE)

# ---- 1. Log returns with SQL -------------------------------------------------
# r_t = ln(P_t / P_{t-1}). LAG() looks at the previous row in date order.
# SQLite has no built-in log, so load RSQLite's math extension first.
con <- dbConnect(SQLite(), "data/tsla.sqlite")
initExtension(con, "math")

df <- dbGetQuery(con, "
  SELECT date,
         adj_close,
         log(adj_close / LAG(adj_close) OVER (ORDER BY date)) AS log_return
  FROM prices
  ORDER BY date
")
dbDisconnect(con)

df$date <- as.Date(df$date)
rets <- df[!is.na(df$log_return), ]      # first day has no previous price
rets$sq_return <- rets$log_return^2

cat(sprintf(
  "Returns: %d days | mean %.3f%% | daily sd %.2f%% | annualised sd %.0f%%\n",
  nrow(rets), 100 * mean(rets$log_return), 100 * sd(rets$log_return),
  100 * sd(rets$log_return) * sqrt(252)
))

# ---- 2. Charts ---------------------------------------------------------------
blue <- "#257de0"
theme_set(
  theme_minimal(base_size = 12) +
    theme(
      plot.title       = element_text(colour = "#191919", face = "bold"),
      plot.subtitle    = element_text(colour = "#666666"),
      axis.text        = element_text(colour = "#666666"),
      axis.title       = element_text(colour = "#666666"),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(colour = "#ececec", linewidth = 0.4),
      plot.background  = element_rect(fill = "white", colour = NA)
    )
)
save_fig <- function(plot, file) {
  ggsave(file.path("figures", file), plot, width = 9, height = 4.5, dpi = 150)
}

p_price <- ggplot(df, aes(date, adj_close)) +
  geom_line(colour = blue, linewidth = 0.5) +
  scale_y_log10(labels = scales::label_dollar()) +
  labs(title = "TSLA adjusted closing price",
       subtitle = "Log scale: equal vertical distances are equal % changes",
       x = NULL, y = "Price (USD, log scale)")
save_fig(p_price, "01_price.png")

p_ret <- ggplot(rets, aes(date, log_return)) +
  geom_hline(yintercept = 0, colour = "#999999", linewidth = 0.3) +
  geom_line(colour = blue, linewidth = 0.3) +
  scale_y_continuous(labels = scales::label_percent()) +
  labs(title = "TSLA daily log returns",
       subtitle = "Centred on zero, but calm and wild periods come in bunches",
       x = NULL, y = "Daily log return")
save_fig(p_ret, "02_returns.png")

p_sq <- ggplot(rets, aes(date, sq_return)) +
  geom_line(colour = blue, linewidth = 0.3) +
  scale_y_continuous(labels = scales::label_number(accuracy = 0.01)) +
  labs(title = "TSLA squared daily log returns",
       subtitle = "A simple proxy for daily variance: spikes cluster in time",
       x = NULL, y = "Squared log return")
save_fig(p_sq, "03_squared_returns.png")

# Autocorrelation of returns vs squared returns: the picture behind Ljung-Box.
acf_df <- function(x, label, max_lag = 40) {
  a <- acf(x, lag.max = max_lag, plot = FALSE)
  data.frame(lag = a$lag[-1], acf = a$acf[-1], series = label)
}
acfs <- rbind(acf_df(rets$log_return, "Returns"),
              acf_df(rets$sq_return,  "Squared returns"))
band <- 1.96 / sqrt(nrow(rets))   # approx. 95% band if there is no autocorrelation

p_acf <- ggplot(acfs, aes(lag, acf)) +
  geom_hline(yintercept = 0, colour = "#999999", linewidth = 0.3) +
  geom_hline(yintercept = c(-band, band), colour = "#999999",
             linewidth = 0.3, linetype = "dashed") +
  geom_segment(aes(xend = lag, yend = 0), colour = blue, linewidth = 0.8) +
  facet_wrap(~series, ncol = 2) +
  labs(title = "Autocorrelation up to 40 trading days",
       subtitle = "Dashed lines: approx. 95% band if there were no autocorrelation",
       x = "Lag (trading days)", y = "Autocorrelation") +
  theme(strip.text = element_text(colour = "#191919", face = "bold", hjust = 0))
save_fig(p_acf, "04_acf.png")

# ---- 3. Tests ----------------------------------------------------------------
# tseries reports p-values only between 0.01 and 0.10 for ADF/KPSS and warns
# when the true value is outside that range; we record that as "<0.01" etc.
p_fmt <- function(p, lo = 0.01, hi = 0.10) {
  if (p <= lo) sprintf("<%.2f", lo) else if (p >= hi) sprintf(">%.2f", hi)
  else sprintf("%.3f", p)
}
log_price <- log(df$adj_close)

# ADF:  null = unit root (non-stationary). Small p -> stationary.
# KPSS: null = stationary.                 Small p -> non-stationary.
# Price is tested in logs (it grows roughly exponentially) with a trend term;
# returns are tested for level stationarity.
adf_p  <- suppressWarnings(adf.test(log_price))
adf_r  <- suppressWarnings(adf.test(rets$log_return))
kpss_p <- suppressWarnings(kpss.test(log_price, null = "Trend"))
kpss_r <- suppressWarnings(kpss.test(rets$log_return, null = "Level"))

# Ljung-Box: null = no autocorrelation up to lag m.
lb <- function(x, m) Box.test(x, lag = m, type = "Ljung-Box")
lb_r10  <- lb(rets$log_return, 10)
lb_sq10 <- lb(rets$sq_return, 10)
lb_sq20 <- lb(rets$sq_return, 20)

tests <- data.frame(
  test      = c("ADF", "KPSS (trend)", "ADF", "KPSS (level)",
                "Ljung-Box, 10 lags", "Ljung-Box, 10 lags", "Ljung-Box, 20 lags"),
  series    = c("log price", "log price", "returns", "returns",
                "returns", "squared returns", "squared returns"),
  null      = c("unit root", "stationary", "unit root", "stationary",
                "no autocorrelation", "no autocorrelation", "no autocorrelation"),
  statistic = round(c(adf_p$statistic, kpss_p$statistic, adf_r$statistic,
                      kpss_r$statistic, lb_r10$statistic, lb_sq10$statistic,
                      lb_sq20$statistic), 3),
  p_value   = c(p_fmt(adf_p$p.value), p_fmt(kpss_p$p.value),
                p_fmt(adf_r$p.value), p_fmt(kpss_r$p.value),
                format.pval(lb_r10$p.value,  digits = 3, eps = 1e-4),
                format.pval(lb_sq10$p.value, digits = 3, eps = 1e-4),
                format.pval(lb_sq20$p.value, digits = 3, eps = 1e-4))
)
print(tests, row.names = FALSE)
write.csv(tests, "results/02_tests.csv", row.names = FALSE)
