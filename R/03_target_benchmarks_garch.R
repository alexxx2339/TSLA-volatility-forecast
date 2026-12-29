# Step 5: define the volatility target, build naive benchmarks, fit GARCH(1,1).
#
# Run from the project root (after R/01_load_to_sqlite.R):
#   Rscript R/03_target_benchmarks_garch.R
#
# Outputs:
#   SQLite table vol_forecasts (target + benchmark forecasts, one row per day)
#   results/03_garch_params.csv, results/03_garch_summary.csv
#   figures/05_target.png, figures/06_garch_vol.png

library(DBI)
library(RSQLite)
library(ggplot2)
library(rugarch)

H         <- 5             # forecast horizon: the next 5 trading days (1 week)
TRAIN_END <- "2019-12-31"  # fit on 2010-2019, hold out 2020 onwards for testing

# ---- 1. Returns (in percent) from SQL ----------------------------------------
# GARCH optimisers behave better with percent returns (3.6) than decimals (0.036).
con <- dbConnect(SQLite(), "data/tsla.sqlite")
initExtension(con, "math")
df <- dbGetQuery(con, "
  SELECT date, ret FROM (
    SELECT date,
           100 * log(adj_close / LAG(adj_close) OVER (ORDER BY date)) AS ret
    FROM prices
  )
  WHERE ret IS NOT NULL
  ORDER BY date
")
df$date <- as.Date(df$date)
n  <- nrow(df)
r2 <- df$ret^2
cs <- c(0, cumsum(r2))       # cs[k + 1] = sum of r2[1..k]

# ---- 2. Target: realised variance over the next H days -----------------------
# target[t] = r2[t+1] + ... + r2[t+H]: only known H days after the forecast date.
df$target <- c(cs[(H + 2):(n + 1)] - cs[2:(n - H + 1)], rep(NA, H))

# ---- 3. Naive benchmarks (each uses data up to and including day t) ----------
# All are forecasts of the same quantity: total variance over the next H days.
past_sum <- function(k) c(rep(NA, k - 1), cs[(k + 1):(n + 1)] - cs[1:(n - k + 1)])

# (a) Random walk: next week will look like the past week.
df$rw <- past_sum(H)

# (b) Moving average: average daily variance over the past month, times H.
df$ma21 <- past_sum(21) / 21 * H

# (c) Historical mean: average daily variance over all data so far, times H.
df$hist <- cs[-1] / seq_len(n) * H

# (d) EWMA (RiskMetrics, lambda = 0.94): recent days weigh more, old days fade.
lambda <- 0.94
ewma <- numeric(n)
ewma[1] <- mean(r2[1:21])                    # starting value
for (t in 2:n) ewma[t] <- lambda * ewma[t - 1] + (1 - lambda) * r2[t]
df$ewma <- ewma * H
df$ewma[1:20] <- NA                          # drop the warm-up period

df$sample <- ifelse(df$date <= as.Date(TRAIN_END), "train", "test")

# Store in SQLite so Step 6 can evaluate every forecast in one place.
out <- df
out$date <- format(out$date, "%Y-%m-%d")
dbWriteTable(con, "vol_forecasts",
             out[, c("date", "sample", "ret", "target", "rw", "ma21", "hist", "ewma")],
             overwrite = TRUE)
dbDisconnect(con)

# Annualised volatility (decimal) from an H-day variance in %^2.
ann_vol <- function(v_h) sqrt(v_h / H * 252) / 100

cat(sprintf("Train: %s to %s (%d days) | Test: %s to %s (%d days)\n",
            min(df$date[df$sample == "train"]), max(df$date[df$sample == "train"]),
            sum(df$sample == "train"),
            min(df$date[df$sample == "test"]), max(df$date[df$sample == "test"]),
            sum(df$sample == "test")))

# ---- 4. GARCH(1,1) on the training sample ------------------------------------
# sigma2[t] = omega + alpha * eps[t-1]^2 + beta * sigma2[t-1]
# Student-t errors, because TSLA has far more extreme days than a normal allows.
train <- df[df$sample == "train", ]
spec <- ugarchspec(
  variance.model     = list(model = "sGARCH", garchOrder = c(1, 1)),
  mean.model         = list(armaOrder = c(0, 0), include.mean = TRUE),
  distribution.model = "std"
)
fit <- ugarchfit(spec, data = train$ret, solver = "hybrid")

params <- as.data.frame(fit@fit$robust.matcoef)
names(params) <- c("estimate", "robust_se", "t_value", "p_value")
params <- cbind(parameter = rownames(params), round(params, 4))
print(params, row.names = FALSE)
write.csv(params, "results/03_garch_params.csv", row.names = FALSE)

# Diagnostics: if GARCH captured the clustering, standardised residuals
# squared should show no autocorrelation left.
z <- as.numeric(residuals(fit, standardize = TRUE))
lb_before <- Box.test(train$ret^2, lag = 10, type = "Ljung-Box")
lb_after  <- Box.test(z^2, lag = 10, type = "Ljung-Box", fitdf = 2)

summary_tbl <- data.frame(
  measure = c("persistence (alpha1 + beta1)", "half-life of a shock (days)",
              "long-run annualised volatility", "Student-t degrees of freedom",
              "Ljung-Box p, squared returns (10 lags)",
              "Ljung-Box p, squared std. residuals (10 lags)",
              "log-likelihood"),
  value = c(round(persistence(fit), 4), round(halflife(fit), 1),
            sprintf("%.0f%%", 100 * sqrt(uncvariance(fit) * 252) / 100),
            round(coef(fit)[["shape"]], 2),
            format.pval(lb_before$p.value, digits = 3, eps = 1e-4),
            format.pval(lb_after$p.value, digits = 3),
            round(likelihood(fit), 1))
)
print(summary_tbl, row.names = FALSE)
write.csv(summary_tbl, "results/03_garch_summary.csv", row.names = FALSE)

# ---- 5. Charts ---------------------------------------------------------------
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

# The target over time, with the test period shaded.
test_start <- min(df$date[df$sample == "test"])
p_target <- ggplot(df[!is.na(df$target), ], aes(date, ann_vol(target))) +
  annotate("rect", xmin = test_start, xmax = max(df$date),
           ymin = -Inf, ymax = Inf, fill = "#f2f2f2") +
  annotate("text", x = test_start, y = Inf, label = "  Test period",
           hjust = 0, vjust = 1.5, colour = "#666666", size = 3.5) +
  geom_line(colour = blue, linewidth = 0.3) +
  scale_y_continuous(labels = scales::label_percent()) +
  labs(title = "Forecast target: TSLA volatility over the next 5 trading days",
       subtitle = "Realised from squared daily returns, annualised",
       x = NULL, y = "Annualised volatility")
save_fig(p_target, "05_target.png")

# GARCH conditional volatility vs the past month's realised volatility.
train$garch_vol <- as.numeric(sigma(fit)) * sqrt(252) / 100
train$ma21_vol  <- sqrt(train$ma21 / H * 252) / 100
grey <- "#9c9c9c"
lab_df <- data.frame(
  date  = max(train$date),
  y     = c(tail(train$garch_vol, 1), tail(train$ma21_vol, 1)),
  label = c("GARCH(1,1)", "Past 21 days")
)
p_garch <- ggplot(train, aes(date)) +
  geom_line(aes(y = ma21_vol), colour = grey, linewidth = 0.4, na.rm = TRUE) +
  geom_line(aes(y = garch_vol), colour = blue, linewidth = 0.6) +
  geom_text(data = lab_df, aes(y = y, label = label), hjust = -0.05,
            colour = "#191919", size = 3.5) +
  scale_x_date(expand = expansion(mult = c(0.01, 0.12))) +
  scale_y_continuous(labels = scales::label_percent()) +
  labs(title = "GARCH(1,1) volatility on the training sample (2010-2019)",
       subtitle = "Annualised. GARCH reacts to shocks, then decays toward its long-run level",
       x = NULL, y = "Annualised volatility")
save_fig(p_garch, "06_garch_vol.png")
