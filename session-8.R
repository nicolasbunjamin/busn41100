###############################################################################
#  BUS 41100 – Applied Regression Analysis
#  Week 8 Review: Time Series Analysis
#  Primary package: forecast  (install with: install.packages("forecast"))
#
#  SECTIONS
#  ─────────────────────────────────────────────────────────────────────────────
#  0.  Setup & Data
#  1.  Visual Exploration & Autocorrelation (ACF)
#  2.  AR(1) Model via lm()
#  3.  AR(1) Slope & Stationarity
#  4.  Unit-Root Testing  [adf.test — mentioned in slides, not demonstrated]
#  5.  ARIMA Models via forecast
#  6.  Trend & Seasonal Models
#  7.  Decomposition with forecast::decompose() / stl()
#  8.  Forecasting with Prediction Intervals  [★ BEYOND SLIDES]
#  9.  Exponential Smoothing (ETS)            [★ BEYOND SLIDES]
#  10. Time-Series Cross-Validation           [★ BEYOND SLIDES]
#  11. Exoplanet Example: Periodicity Testing
#
#  Lines marked  ★ BEYOND SLIDES  cover tools MBAs should know that were
#  not explicitly taught in Week 8. They are clearly flagged throughout.
###############################################################################

## ── 0. SETUP ────────────────────────────────────────────────────────────────

# install.packages(c("forecast", "tseries", "ggplot2"))

library(forecast)   # ts objects, ARIMA, ETS, auto.arima, decompose wrappers
library(tseries)    # adf.test, kpss.test
library(ggplot2)    # for autoplot()

# We use three built-in R datasets so the script is self-contained:
#   AirPassengers  – monthly airline passengers 1949-1960  (from slides)
#   sunspot.year   – annual sunspot counts  (stationary-ish, seasonal)
#   EuStockMarkets – daily European stock indices (random walk demo)

# ── AIRLINE DATA (the "GPT's favorite dataset" from the slides) ──────────────
air <- AirPassengers
air # Already a ts object: monthly, 1949-1960

# For lm()-based work we need a plain data frame
air_df <- data.frame(
  passengers = as.numeric(air),
  month      = cycle(air),                        # 1..12
  t          = seq_along(air)                     # linear time index
)


###############################################################################
#  1.  VISUAL EXPLORATION & AUTOCORRELATION FUNCTION (ACF)
###############################################################################

# ── 1.1  Time plot – the first thing you always do ───────────────────────────
par(mfrow = c(1,1))
plot(air, main = "Monthly Airline Passengers 1949-1960",
     ylab = "Passengers (000s)", col = "steelblue", lwd = 2)

# ── 1.2  Log transform – variance stabilisation (from slides) ────────────────
log_air <- log(air)
plot(log_air, main = "Log Airline Passengers",
     ylab = "log(Passengers)", col = "darkgreen", lwd = 2)

# ── 1.3  ACF plot – reveals autocorrelation structure ────────────────────────
dev.off()
par(mfrow = c(1, 2))
acf(log_air,  lag.max = 36, main = "ACF – Log Airline Passengers")
# Annual seasonality: positive spike at lag 12, 24 …
# Slow decay of the envelope → non-stationary (trend present)

acf(diff(log_air), lag.max = 36, main = "ACF – First Difference of Log Passengers")
# After one difference the series is much more stationary


###############################################################################
#  2.  AR(1) MODEL VIA lm()
###############################################################################

# ── 2.1  Fit an AR(1) for the log-airline series ────────────────────────────
n_obs   <- length(log_air)
logYt   <- tail(as.numeric(log_air), n_obs - 1) # drop the first obs
logYt_1 <- head(as.numeric(log_air), n_obs - 1) # drop the last obs
t_idx   <- seq(2, n_obs)
sin12   <- sin(2 * pi * t_idx / 12) # seasonality
cos12   <- cos(2 * pi * t_idx / 12) # seasonality

# Full model from slides: log(Y_t) ~ log(Y_{t-1}) + t + sin(2πt/12) + cos(2πt/12)
air_lm <- lm(logYt ~ logYt_1 + t_idx + sin12 + cos12)
summary(air_lm)

# ── 2.2  Diagnostics ─────────────────────────────────────────────────────────
par(mfrow = c(2, 2))
plot(air_lm)                          # Standard MLR diagnostics. Looks well

par(mfrow = c(1, 2))
plot(air_lm$residuals, type = "l", main = "Residuals vs Time",
     ylab = "Residual", col = "firebrick")
abline(h = 0, lty = 2)
acf(air_lm$residuals, main = "ACF of Residuals")
# Some residual seasonality remains → motivates ARIMA/dummy variables

par(mfrow = c(1, 1))

# ── 2.3  Adding holiday dummy variables (from slides) ────────────────────────
month_seq <- rep(1:12, length.out = n_obs)[t_idx]
holidays  <- month_seq %in% c(3, 6, 7, 8, 12)
jan       <- month_seq == 1
nov       <- month_seq == 11
jul       <- month_seq == 7

air_lm2 <- lm(logYt ~ logYt_1 + t_idx + sin12 + cos12 +
                 holidays + jan + nov + jul)
summary(air_lm2)

# Check that residual ACF is now cleaner
acf(air_lm2$residuals, main = "ACF of Residuals – Extended Model")


###############################################################################
#  3.  AR(1) SLOPE & STATIONARITY
###############################################################################

# ── SIMULATED SERIES FOR AR(1) DEMOS ────────────────────────────────────────
set.seed(42)
simulate_ar1 <- function(beta1, n = 500, sd = 1) {
  y <- numeric(n); y[1] <- 0
  for (i in 2:n) y[i] <- beta1 * y[i-1] + rnorm(1, sd = sd)
  y
}

y_stationary   <- simulate_ar1(0.80)   # |β₁| < 1 → mean-reverting
y_random_walk  <- simulate_ar1(1.00)   # |β₁| = 1 → wanders
y_explosive    <- simulate_ar1(1.02)   # |β₁| > 1 → explodes

par(mfrow = c(1,3))
plot(y_stationary, main = "|β1| < 1", lwd = 2, type = "l")
plot(y_random_walk, main = "|β1| = 1", lwd = 2, type = "l")
plot(y_explosive, main = "|β1| > 1", lwd = 2, type = "l")

# ── 3.1  Visualise the three AR(1) regimes ───────────────────────────────────
par(mfrow = c(3, 2))

plot(y_stationary,  type = "l", col = "darkgreen",
     main = "AR(1) – Stationary (β₁ = 0.8)", ylab = "Y_t")
abline(h = 0, lty = 2, col = "grey50")
acf(y_stationary, main = "ACF – Stationary")

plot(y_random_walk, type = "l", col = "steelblue",
     main = "AR(1) – Random Walk (β₁ = 1.0)", ylab = "Y_t")
acf(y_random_walk, main = "ACF – Random Walk")
# Slow ACF decay: hallmark of a non-stationary series

plot(y_explosive,   type = "l", col = "firebrick",
     main = "AR(1) – Explosive (β₁ = 1.02)", ylab = "Y_t")
acf(y_explosive[1:50], main = "ACF – Explosive (first 50 obs)")


# ── 3.2  Random Walk Hypothesis in finance ───────────────────────────────────
# Fit AR(1) to a simulated random walk and test H₀: β₁ = 1
par(mfrow = c(1, 1))
Yt   <- tail(y_random_walk, length(y_random_walk) - 1)
Yt_1 <- head(y_random_walk, length(y_random_walk) - 1)
rw_fit <- lm(Yt ~ Yt_1)
summary(rw_fit)
confint(rw_fit)              # Does the 95% CI for Yt_1 contain 1?
plot(Yt, type = "l", col = "steelblue",
     main = "AR(1) – Random Walk (β₁ = 1.0)", ylab = "Y_t")
lines(Yt_1, type = "l", col = "cyan")
legend("bottomleft", col = c("steelblue", "cyan"), 
       lty = rep(1, 2), legend = c("Yt", "Yt-1"),  bty = "n")

###############################################################################
#  4.  UNIT-ROOT TESTING  ★ BEYOND SLIDES (adf.test mentioned but not shown)
###############################################################################
# ★ BEYOND SLIDES
# The slides mention adf.test as "a better method" for the Random Walk
# Hypothesis test but don't demonstrate it. Here we show both standard tests.
#
# Augmented Dickey-Fuller (ADF): H₀ = unit root (non-stationary)
#   → reject H₀ if p-value < 0.05  → series is stationary
#
# KPSS test: H₀ = stationary
#   → reject H₀ if p-value < 0.05  → series is non-stationary
#
# Use both together: if ADF rejects AND KPSS does not reject → confidently stationary

cat("\n=== Unit Root Tests: RANDOM WALK SERIES ===\n")
adf.test(y_random_walk)    # Expect: large p-value (cannot reject unit root)
kpss.test(y_random_walk)   # Expect: small p-value (reject stationarity)

cat("\n=== Unit Root Tests: STATIONARY SERIES ===\n")
adf.test(y_stationary)     # Expect: small p-value (reject unit root)
kpss.test(y_stationary)    # Expect: large p-value (cannot reject stationarity)

cat("\n=== Unit Root Tests: LOG AIRLINE PASSENGERS ===\n")
adf.test(as.numeric(log_air))           # Will likely not reject unit root
adf.test(diff(as.numeric(log_air)))     # First difference → stationary

# Practical rule of thumb for ARIMA(p, d, q):
# d = number of differences needed to achieve stationarity


###############################################################################
#  5.  ARIMA MODELS VIA forecast
###############################################################################
# ONLY FOR ILLUSTRATION - NOT PART OF MAIN COURSE
#
# ── 5.1  auto.arima() – automatic model selection ────────────────────────────
# The slides describe ARIMA as an extension but leave details to BUS 41910.
# auto.arima() is explicitly listed in the slides as useful functionality.
air_arima <- auto.arima(log_air, seasonal = TRUE, stepwise = FALSE,
                         approximation = FALSE) # NOTE: takes time!
# stepwise=FALSE and approximation=FALSE do a more thorough search
summary(air_arima)
# Typical result: ARIMA(0,1,1)(0,1,1)[12]  – the "airline model"

# ── 5.2  Residual diagnostics for ARIMA ─────────────────────────────────────
checkresiduals(air_arima)
# Ljung-Box test p-value > 0.05 → residuals are white noise → good fit

# ── 5.3  Manual ARIMA specification ─────────────────────────────────────────
# For deeper understanding: specify ARIMA(p,d,q)(P,D,Q)[m] manually
air_arima_manual <- Arima(log_air,
                           order    = c(0, 1, 1),   # non-seasonal: d=1 difference, MA(1)
                           seasonal = c(0, 1, 1))   # seasonal:    D=1 seasonal diff, SMA(1)
summary(air_arima_manual)

# Compare AIC scores
cat("\nauto.arima AIC:", air_arima$aic)
cat("\nManual ARIMA AIC:", air_arima_manual$aic, "\n")


###############################################################################
#  6.  TREND & SEASONAL MODELS
###############################################################################

# ── 6.1  Adding a linear trend ───────────────────────────────────────────────
# For a beer-like dataset: Y_t = β₀ + β₁ Y_{t-1} + β₂ t + ε_t
set.seed(7)
n_beer <- 72   # 6 years of monthly data
t_beer <- 1:n_beer
trend  <- 0.3 * t_beer
season <- 10 * sin(2 * pi * t_beer / 12)
noise  <- arima.sim(list(ar = 0.5), n = n_beer, sd = 3)
beer   <- 30 + trend + season + noise

beer_df     <- data.frame(
  Yt    = beer,
  Yt_1  = c(NA, beer[-n_beer]),
  t     = t_beer,
  sin12 = sin(2 * pi * t_beer / 12),
  cos12 = cos(2 * pi * t_beer / 12)
)
beer_df <- beer_df[-1, ]    # remove row with NA lag

beer_lm <- lm(Yt ~ Yt_1 + t + sin12 + cos12, data = beer_df)
summary(beer_lm)

par(mfrow = c(1, 1))
plot(t_beer, beer, type = "l", col = "grey60",
     main = "Simulated Beer Sales – Fit vs Actual",
     ylab = "Production", xlab = "Month")
lines(beer_df$t, fitted(beer_lm), col = "firebrick", lwd = 2)
legend("topleft", c("Actual", "Fitted AR+Trend+Season"),
       col = c("grey60", "firebrick"), lty = 1, bty = "n")

# ── 6.2  Alternative: dummy-variable seasonality ─────────────────────────────
# Each month gets its own intercept (11 dummies, January is baseline)
month_factor <- factor(rep(1:12, 6))
beer_df2 <- beer_df
beer_df2$month <- month_factor[-1]   # align with lagged frame

beer_lm_dummies <- lm(Yt ~ Yt_1 + t + month, data = beer_df2)
# Compare: sine/cosine uses 2 periodic parameters; dummies use 11
# They capture different levels of seasonal granularity
cat("\nSine/Cosine model AIC:", AIC(beer_lm))
cat("\nDummy month model AIC:", AIC(beer_lm_dummies), "\n")


###############################################################################
#  7.  DECOMPOSITION
###############################################################################

# ── 7.1  Classical decomposition (from slides) ───────────────────────────────
air_decomp <- decompose(log_air, type = "additive")
plot(air_decomp, col = "steelblue")
# Separates: trend, seasonal, random (residual)

# ── 7.2  STL decomposition  ★ BEYOND SLIDES ──────────────────────────────────
# ★ BEYOND SLIDES
# STL (Seasonal and Trend decomposition using Loess) is more flexible and
# robust than classical decompose():
#   • handles any seasonal period
#   • robust to outliers (use robust=TRUE)
#   • seasonal component can change over time
air_stl <- stl(log_air, s.window = "periodic", robust = TRUE)
plot(air_stl, main = "STL Decomposition – Log Airline Passengers")

# You can extract the components:
trend_component    <- air_stl$time.series[, "trend"]
seasonal_component <- air_stl$time.series[, "seasonal"]
remainder          <- air_stl$time.series[, "remainder"]

# Seasonally adjusted series (often used in press releases for economic data)
air_seasonally_adj <- log_air - seasonal_component
par(mfrow = c(1, 1))
plot(log_air, col = "grey70",
     main = "Log Passengers: Original vs Seasonally Adjusted")
lines(air_seasonally_adj, col = "darkred", lwd = 2)
legend("topleft", c("Original", "Seasonally Adjusted"),
       col = c("grey70", "darkred"), lty = 1, bty = "n")


###############################################################################
#  8.  FORECASTING WITH PREDICTION INTERVALS  ★ BEYOND SLIDES
###############################################################################
# ★ BEYOND SLIDES
# The slides show one-step-ahead fitted values but do not discuss multi-step
# forecasting or prediction intervals. In practice, conveying uncertainty
# around a forecast is critical for business decisions.

# forecast() produces point forecasts + 80% and 95% prediction intervals
air_fc <- forecast(air_arima, h = 24)   # 24 months ahead (2 years)
print(air_fc)

# autoplot() gives a clean ggplot2 visualisation (part of forecast package)
autoplot(air_fc) +
  labs(title = "24-Month Ahead Forecast – Log Airline Passengers",
       x = "Year", y = "log(Passengers)") +
  theme_minimal()

# To forecast on the original scale (back-transform the log):
fc_original_scale <- exp(air_fc$mean)
fc_lo95  <- exp(air_fc$lower[, "95%"])
fc_hi95  <- exp(air_fc$upper[, "95%"])

forecast_df <- data.frame(
  period = time(air_fc$mean),
  point  = as.numeric(fc_original_scale),
  lo95   = as.numeric(fc_lo95),
  hi95   = as.numeric(fc_hi95)
)
cat("\nForecasts on original passenger scale (first 6 months):\n")
print(head(forecast_df))

# Key MBA takeaway: prediction intervals widen with the forecast horizon.
# Always show uncertainty bands — do NOT just report the point forecast!

###############################################################################
#  SUMMARY OF KEY FUNCTIONS
###############################################################################
#
#  Base R / stats
#  ─────────────────────────────────────────────────────────────────────
#  ts()             Create a time-series object
#  acf()            Autocorrelation function plot
#  pacf()           Partial ACF  [★ BEYOND SLIDES: helps choose AR order]
#  lag()            Lagged series
#  lm()             Fit AR models, seasonal regression, trend models
#  anova()          F-test comparing nested models
#  decompose()      Classical additive/multiplicative decomposition
#
#  tseries package
#  ─────────────────────────────────────────────────────────────────────
#  adf.test()       Augmented Dickey-Fuller unit-root test (test of Random walk)
#
#  forecast package
#  ─────────────────────────────────────────────────────────────────────
#  auto.arima()     Automatic ARIMA model selection (from slides)
#  Arima()          Manual ARIMA specification
#  checkresiduals() Ljung-Box test + ACF + histogram of residuals
#  forecast()       Multi-step forecasts with PI  [★ BEYOND SLIDES]
#  autoplot()       ggplot2-friendly time-series and forecast plots
#
###############################################################################
