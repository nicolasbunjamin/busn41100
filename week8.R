#' Week 8: BUS 41100 
#' Time Series
#' Panos Toulis (panos.toulis@chicagobooth.edu)
#'

rm(list=ls())

weather = read.csv("weather.csv")
beer = read.csv("beer.csv")
airline = read.csv("airline.csv")
par(mfrow=c(1, 1))
###############################
#  1. Intro plots
##############################
# weather plot shows 'sticky' data (time-series)
plot(weather$temp, xlab="day", ylab="temp", type="l", col=2, lwd=2)

## See what happens if we break time dependence:
n = nrow(weather)
weather2 = weather[sample(sample(1:n)), ]
plot(weather2, xlab="day", ylab="temp", type="l", col=2, lwd=2)

# beer production shows seasonality
plot(beer$prod, xlab="month", ylab="beer", type="l", col=4, lwd=2)

## random noise has no seasonality
plot(rnorm(200), xlab="t", ylab="Y_t", type="l", col=6, lwd=2)

# food inspections
library(dplyr)
library(lubridate) # for date transformations
library(zoo) # for rolling mean
ins = read.csv("Food_Inspections_Downtown.csv")
ins$Violations = NULL
ins$Inspection.Date = as.Date(ins$Inspection.Date, format="%m/%d/%Y")
ins = ins %>% arrange(Inspection.Date)
ins = ins %>% mutate(SimpleDate=as.Date(paste0(format(ins$Inspection.Date, "%Y-%m"), "-01")),
                     Year=year(SimpleDate))
# summarize data
ins1 = ins %>% group_by(SimpleDate) %>% summarize(num=n(), succ=mean(Results=="Pass"), year=mean(Year))
ins1 = ins1 %>% arrange(SimpleDate)
ins1 = ins1 %>% filter(num > 50) # incomplete data for last days
ins1 = ins1 %>% mutate(rolling_mean = rollmean(num, k = 12, fill = NA, align = "center")) # yearly running avg.

head(ins1)
library(ggplot2)
ggplot(ins1, aes(x = SimpleDate, y = num)) +
   geom_line(aes(y = num, color = "Original"), size = 1) +
  geom_line(aes(y = rolling_mean, color = "Smoothed"), size = 1) +
  labs(title = "Monthly inspections",
       x = "Date",
       y = "Value") +
 theme_minimal()

# How about success rate?
library(ggplot2)
ggplot(ins1, aes(x = SimpleDate, y = succ)) +
  geom_line(aes(y = succ, color = "Original"), size = 1) +
  labs(title = "Success rate",
       x = "Date",
       y = "Value") +
  theme_minimal()

# Not great..

# dygraphs
library(dygraphs)
library(xts)
obj = xts(ins1$num, order.by=ins1$SimpleDate)
dygraph(obj)
dygraph(obj) %>% dyRangeSelector()

# organize by zip code as well
ins1 = ins %>% group_by(SimpleDate, Zip) %>% summarize(num=n(), succ=mean(Results=="Pass"), year=mean(Year))
ins1 = ins1 %>% arrange(SimpleDate) 
head(ins1)

# Improve by a cumulative plot. Ask GPT! 
# how could I produce the following plot: One line for the zip that has the lowest counts. A second line on top of the first one that adds up the lowest + second lowest counts, and so on.
ranked_df <- ins1 %>%
  group_by(Zip) %>%
  summarise(total_value = sum(num)) %>%
  arrange(total_value) %>%
  mutate(rank = row_number())  # Rank zips by total counts

ins1 <- ins1 %>%
  inner_join(ranked_df, by = "Zip")

cumulative_df <- ins1 %>%
  group_by(SimpleDate) %>%
  arrange(rank) %>%
  mutate(cumulative_value = cumsum(num)) %>%
  ungroup()

ggplot(cumulative_df, aes(x = SimpleDate, y = cumulative_value, 
                          group = rank, color = as.factor(Zip))) +
  # geom_line(size = 1) +
  geom_smooth(se = FALSE, method = "loess", size = 1, span=0.3) +  # Smoothing applied
 geom_vline(xintercept = as.Date("2016-02-01", format="%Y-%m-%d"))+
  labs(title = "Cumulative Counts by Ranked Zip",
       x = "Date",
       y = "Cumulative Counts",
       color = "Rank") +
  theme_minimal()

# 60607 includes West Loop + South Loop
# 60611 Streeterville
# 60605 South Loop
# 2016 was a pivotal moment: https://www.nbcchicago.com/news/local/emanuel-reveals-2016-budget-proposal-including-historic-property-tax-hike/1986292/
# Total food inspections trending down (top line)
# Small uptick in 60607 after pandemic. And 60605 (South Loop)
# 

# Decompose (use original ins1)
yt = ts(ins1$num, start=c(2010, 1), frequency = 12)

acf(yt, lag=24) # evidence for yearly periodicity

d = decompose(yt)
plot(d, lwd=2, col="blue")

###############################
#   2. Autocorrelation plots
##############################
Yt = weather$temp
Yt_1  = lag(Yt, 1)
par(mar=rep(5, 4))
plot(Yt_1, Yt, pch=20, col="blue")
text(10, 40, sprintf("Corr = %.2f", cor(Yt, Yt_1)), cex=1.5, col="red")
cor(Yt_1, Yt, use="complete.obs")

##  Plot more lags. Lag = 2
par(mfrow=c(1, 2))
Yt_2 = lag(Yt, 2)
plot(Yt_2, Yt, pch=20, col="blue")
text(10, 40, sprintf("Lag 2 Corr = %.2f", cor(Yt, Yt_2, use="complete.obs")), cex=1, col="red")
cor(Yt_2, Yt, use="complete.obs")

# Lag = 3
Yt_3 = lag(Yt, 3)
plot(Yt_3, Yt, pch=20, col="blue")
text(10, 40, sprintf("Lag 3 Corr = %.2f", cor(Yt, Yt_3,  use="complete.obs")), cex=1, col="red")


###############################
# 3. ACF function    
##############################
# Autocorrelation plots (acf)
par(mfrow=c(1, 1))
w = weather$temp
print(acf(w))
acf(w)

## 
acf(beer)

## 
acf(rnorm(2000))

# some ACF plots


###############################
# 4. Autoregression model (AR)
##############################
# AR(1) for the weather data.
Yt = weather$temp
Yt_1 = lag(Yt, 1)
tempreg = lm(Yt ~ Yt_1)
summary(tempreg) ## abbreviated output

#Diagnostics
par(mfrow=c(2, 2))
plot(tempreg, pch=20, col="blue")
par(mfrow=c(1, 1))
# Residuals do not have seasonality.
acf(tempreg$residuals)

# From ChatGPT: "In R, I have a data frame "weather" with column "temp". Run an AR(1) model and produce the output. Using the output and any potential visual information, summarize whether the AR(1) fit is adequate. Give the output in combined R code."
# Fit AR(1) model
ar1_model <- arima(weather$temp, order = c(1, 0, 0))

# Display model output
summary(ar1_model)

# Extract residuals
res <- residuals(ar1_model)

# Diagnostic plots
par(mfrow = c(2,2))
plot(weather$temp, type = "l", main = "Temperature Series")
acf(weather$temp, main = "ACF of Temperature")
acf(res, main = "ACF of Residuals")
pacf(res, main = "PACF of Residuals")

# Ljung-Box test for residual autocorrelation
Box.test(res, lag = 20, type = "Ljung-Box")

############################################################
# HOW TO INTERPRET THE OUTPUT (replace with your results):
#
# 1. Check AR(1) coefficient:
#    - Should be statistically significant (p < 0.05)
#    - |phi| < 1 for stationarity
#
# 2. Check residual ACF:
#    - No significant spikes → good fit
#
# 3. Ljung-Box test:
#    - p > 0.05 → residuals resemble white noise → adequate fit
#    - p < 0.05 → remaining autocorrelation → AR(1) not adequate
#
# Adequacy Summary Template:
# If residual ACF shows no significant autocorrelation and
# Ljung-Box p-value > 0.05, the AR(1) model appears adequate.
# Otherwise, a higher-order AR model may be needed.
############################################################



# 4b. Beer data 
n = nrow(beer)
Yt = beer$prod
Yt_1 = lag(beer$prod,1)
beerreg = lm(Yt ~ Yt_1)
summary(beerreg) ## abbreviated output

# residuals also have autocorrelation because of seasonality.
acf(beerreg$residuals)  
# Yt ~ Yt_1 does not capture the annual seasonality.

# smooth out residual plot to see the periodicity
plot(beerreg$residuals, pch=20, cex=1.2, type="l", ylab="residuals")
f = loess(beerreg$residuals ~ seq(1, length(beerreg$residuals)), span = 0.2) # smoothing
lines(predict(f), col="red", lwd=3)

# Interpretation of beta_1
###############################
# 5.Random walk
##############################
rm(list=ls())
par(mfrow=c(1, 1))
N = 2000
epsilon = rnorm(N)
rw = cumsum(epsilon) # Y1 = e1, Y2 = Y1 + e2 = e1 + e2, ...
plot(rw, col="blue", type="l")
# points(rw, col="purple", pch="x")
acf(rw)

all_eps = c()
t0 = proc.time()[3]
par(mfrow=c(1, 1))
BET = 100
for(i in 1:1e3) {
  epsilon = rnorm(200)
  all_eps = c(all_eps, epsilon)
  rw = cumsum(all_eps) # has random walk data.
  
  # Plot every 1 seconds
  if(proc.time()[3] - t0 > 1) {
    plot(rw, type="l", ylab="random walk") # shows that random walk just wanders around.
    t0 = proc.time()[3]
    if(max(rw) > BET) abline(h=100, col="blue", lwd=2)
    if(min(rw) < -BET) abline(h=-100, col="red", lwd=2)
    
  }
  Sys.sleep(1)
}

# 5b. Dow Jones.
rm(list=ls())
par(mfrow=c(1, 1))
DowJones = read.csv("dja.csv")

dja = DowJones$DJA  # Dow Jones data.
plot(dja, type="l", col="blue") # looks like a random walk
# AR(1) shows evidence for random walk.
Yt = dja
Yt_1 = lag(dja, 1)
fit = lm(Yt ~ Yt_1)
print(summary(fit))

# Yt = 3253.251 + 0.9914*(Yt_1 - 3253.876)
confint(fit) # 1 should be included in CI.

## Returns, however, are more like noise.
par(mfrow=c(1, 1))
returns = (Yt - Yt_1) / Yt_1
plot(returns, type="l", col=3, xlab="day", ylab="DJA Return")
k = length(returns)
par(mfrow=c(1, 1))
##
Rt = tail(returns, k-1)
Rt_1 = head(returns, k-1)
ret = lm(Rt ~ Rt_1)
print(summary(ret))

###############################
# 5. Simulating AR(1) series.
##############################
runAR = function(beta0=0.1, beta1=0.8, tmax=1e2, sigma=0.6, y_start=0) {
  # Let's try stationary series (beta1 < 1)
  N = tmax
  Y = c(y_start)
  epsilon = rnorm(N, sd=sigma)  # random noise at every t.
  par(mfrow=c(2, 1))
  mu = beta0 / (1 - beta1)
  for(t in 1:length(epsilon)) {
    yt_1 = tail(Y, 1)
    yt = beta0 + beta1 * yt_1 + epsilon[t]
    Y = c(Y, yt)
  }
  par(mfrow=c(1, 1))
  plot(Y, type="l", col="blue", lwd=1)
  abline(h=mu, col="darkgray", lty=3, lwd=1)
  return(Y)
  # acf(Y)
}

# runAR(1) # random walk
Yt= runAR()
Yt_1 = lag(Yt, 1)
fit = lm(Yt ~ Yt_1)
summary(fit)
# estimate of mean level
0.23827/(1-0.63048)

###############################
# 6. Stationarity
##############################
stationary = function(beta0=0.2, beta1=0.8, sigma=1) {
  # Let's try starionaty series (beta1 < 1)
  nreps = 500
  tmax = 2e3
  
  Y = matrix(0, nrow=nreps, ncol=1)
  for(t in 2:tmax) {
    # Generate new Yt
    epsilon = rnorm(nreps, sd=sigma)  # random noise at every t.
    yt_1 = Y[, t-1]
    yt = beta0 + beta1 * yt_1 + epsilon  # AR(1)
    Y = cbind(Y, yt)
  }
  # keep only some of them
  all_yt = Y[, c(10, tmax/2, tmax)]
  colnames(all_yt) = c("y10", "y1000", "y2000")
  return(all_yt)
}

par(mfrow=c(1, 1))
beta0 = 10; beta1 = 1; sigma=3
# Get 500 samples of Yt for t = 1000
y = stationary(beta0 = beta0, beta1 = beta1, sigma = sigma)

## Plot distributions
par(mar=rep(6, 4))

y10 = y[,1]
y1000 = y[, 2]  # Y_t at t=1000
y2000 = y[,3] # Y_t at t=2000
hist(y1000, xlim=c(9500, 20000), xlab="Yt values" , col=rgb(1, 0, 0, alpha=0.4), breaks=30, cex.lab=2,
     main=expression(paste("Y"[1000], "  and  ", "Y"[2000])), cex.main=2.5, freq=F)
hist(y2000, col=rgb(0, 0, 1, alpha=0.4), add=T, breaks=20, freq=F)

qqplot(y1000, y2000, pch=20)
abline(0, 1, col="red")

# Distributions are very close to each other.
# They also look normal. And we know the mean and variances (theoretically)
mean(y1000)
mean(y2000)
print(beta0 / (1 - beta1)) # theoretical mean

# But at Y_10 we don't have stationarity yet.
hist(y1000, col=rgb(1, 0, 0, alpha=0.4), breaks=30, main="Y_1000 
     and Y_10", freq=F, xlim=c(min(y10, y1000), max(y10, y1000)))
hist(y10, col=rgb(0, 0, 1, alpha=0.4), add=T, breaks=20, freq=F)

qqplot(y1000, y10, pch=20)
abline(0, 1, col="red")

print(mean(y10))  # not stationarity yet.

# Mean reversion
beta0 = 5; beta1 = 0.9; sigma=3
set.seed(41100)
y = runAR(beta0=1, beta1 = 0.9, sigma=2, y_start=0) # mean-reverting to line y=mu.
x1 = which.max(y); y1 = max(y)
points(x1, y1, col="red", pch=20, cex=2)
text(x1+16,  y1, "Will revert to mean", col="red")
arrows(x1 + 16, y1-1, x1+16, y1-7, lwd=2, col="red")

x2 = which.min(y); y2 = min(y)
points(x2, y2, col="darkgreen", pch=20, cex=2)
text(x2 + 14,  y2, "Will revert to mean", col="darkgreen")
arrows(x2 + 14, y2+1, x2 + 14, y2+16, lwd=2, col="darkgreen")


runAR(beta0=1, beta1 = -0.9, sigma=20) # mean reverting but constantly alternating around y=mu.

# Estimating the mean level
y = runAR()
Yt = y
Yt_1 = lag(y, 1)
fit = lm(Yt ~ Yt_1)
summary(fit)
0.0754/(1-0.8483)

## Trading game.
rm(list=ls())
load("trading_params.rda")
# hidden params
beta0 = params$beta0; beta1=params$beta1; tmax=params$tmax; sigma=params$sigma
# Assume stationary series (beta1 < 1)
t0_start = proc.time()[3] # time we started simulation.
N = tmax # total time
Y = c(10) # stock price

epsilon = rnorm(N, sd=sigma)  # random noise at every t.
par(mfrow=c(2, 1))

MONEY = 1000 # initial cash
MONEY_0 = MONEY
OWN = 50  # initial stock ownership
cols = c("black")

# Trading game
for(t in 1:length(epsilon)) {
  yt_1 = tail(Y, 1)  # Y_{t-1}
  # sample new stock price
  yt = beta0 + beta1 * yt_1 + epsilon[t]
  Y = c(Y, yt)
  
  # Fit AR(1) model after a few iterations.
  if(t > 10) {
    # Estimate mean-level
    Yt = tail(Y, length(Y)-1)
    Yt_1 = head(Y, length(Y)-1)
    fit = lm(Yt ~ Yt_1)
    bhat = coef(fit)
    s = summary(fit)$sigma
    mu_hat = bhat[1] / (1-bhat[2]) # b1/(1-b0)
    # mu_hat = estimate of mean level.
    
    ## Sell if Y - mu_hat > 2 * se
    ## Buy if Y - mu_hat < -2 * se
    if((yt - mu_hat > 2*s) & (OWN > 0) ) {
      # Sell one unit if HIGH and we own stock.
      OWN = OWN - 1
      MONEY = MONEY + yt  # sell one unit.
      cols = c(cols, "red")
    } else if( (yt - mu_hat < -2*s) & (MONEY > yt)) {
      # Buy 1 unit if at LOW at have enough MONEY
      OWN = OWN + 1
      MONEY = MONEY - yt  # buy one unit.
      cols = c(cols, "blue")
    } else {
      cols = c(cols, "black")
    }
    
    t1 = proc.time()[3]
    if(t1 - t0_start > 5) {
      options(digits=3)
      t0_start = t1
      mu = beta0/(1-beta1)
      print(paste("Estimate of mu ", mu_hat, " real value = ", mu))
      print(paste("Estimate of sigma ", s, " real value = ", sigma))
      print(paste("OWN = ", OWN, " Money = ", round(MONEY, 2), " Profit=", round(MONEY-MONEY_0, 2)))
      par(mfrow=c(1, 1))
      nterms = 100
      plot(tail(Y, nterms), col=tail(cols, nterms), pch=20, cex=2, 
           xlab=paste("last", nterms, "timepoints"), ylab="stock price")
      lines(tail(Y, nterms), lty=3)
      abline(h=mu, lty=3, col="gray")
      abline(h=mu_hat, lty=3, col="blue")
      legend("bottomleft", legend=c("buy", "sell"), col=c("blue", "red"), pch=c(20, 20))
    }
  }
}

#  Simple Volatility test
rm(list=ls())
par(mfrow=c(1, 1))
DowJones = read.csv("dja.csv")

dja = DowJones$DJA  # Dow Jones data.
plot(dja, type="l", col="blue") # looks like a random walk
# AR(1) shows evidence for random walk.
Yt = dja
Yt_1 = lag(dja, 1)
fit = lm(Yt ~ Yt_1)
print(summary(fit))

# Check for time-varying heteroskedasticity
e_t = fit$residuals
e2 = e_t^2
acf(e2, main="acf of squared residuals from DJA data") # hmm clear patterns. There is volatility.
Box.test(e2, 20)

###############################
# 10. Some R packages
##############################
par(mfrow=c(1, 1))
# install.packages("forecast")
require(forecast)
beer = read.csv("beer.csv")
fit = auto.arima(beer, max.p = 20) # automatic model selection
summary(fit)
# Forecast next 10 observations
plot(forecast(fit, 20))

# ARIMA models

# AR(1) coeff 0.4
acf(arima.sim(n=1000, list(ar=c(0.4))), lag.max = 50)
# AR(1) coeff 0.9
acf(arima.sim(n=1000, list(ar=c(0.9))), lag.max = 50)
# AR(1) coeff 0.98
acf(arima.sim(n=1000, list(ar=c(0.98))), lag.max = 50)

# AR(2) coeff 0.4
acf(arima.sim(n=1000, list(ar=c(0.4, 0.4))), lag.max = 50)
# AR(2) coeff 0.9
acf(arima.sim(n=1000, list(ar=c(0.9, -0.9))), lag.max = 50)
# AR(2) coeff 0.98
acf(arima.sim(n=1000, list(ar=c(0.98, -0.98))), lag.max = 50)

# MA(0) - noise
acf(arima.sim(n=1000, list(ma=c(0.0))), lag.max = 50)
# MA(1) - noise
acf(arima.sim(n=1000, list(ma=c(1))), lag.max = 50)
# MA(1, 1) - noise
acf(arima.sim(n=1000, list(ma=c(1, 1))), lag.max = 50)
# MA(1, -1) - noise
acf(arima.sim(n=1000, list(ma=c(1, -1))), lag.max = 50)

acf(arima.sim(n=1000, list(ar=c(0.8, -0.4,0.2), ma=c(1, 1))), lag.max = 50) 


###############################
# 7. Linear trends
##############################
rm(list=ls())
Y = read.csv("downward.csv")[,1]
par(mfrow=c(1, 1))
par(mar=rep(3,4))
plot(Y, col="blue", type="l")

Yt = Y
Yt_1 = c(NA, head(Yt, length(Yt)-1))

t = seq(1, length(Y)) # this will be the linear trend.("engineered X")

fit = lm(Yt ~ Yt_1 + t)
summary(fit)


###############################
# 8. Seasonality
##############################
rm(list=ls())
beer = read.csv("beer.csv")
par(mfrow=c(1, 1))
Yt = beer$production
plot(Yt, type="l", col="blue")
lines(fit$fitted.values, col="red")
t = seq(1, length(Yt))
acf(Yt)
sin12 = sin(2 * pi * t / 12) # signal repeats every 12 months
cos12 = cos(2 * pi * t / 12)
Yt_1 = c(NA, head(Yt, length(Yt)-1))

fit = lm(Yt ~ sin12 + cos12 + Yt_1)
print(summary(fit))

acf(fit$residuals, lag=50)
acf(Yt, lag=50)

plot(Yt, type="l", col="blue")
lines(fit$fitted.values, lty=3, col="red", lwd=2)

###############################
# 9. Airline data
##############################
rm(list=ls())
airline = read.csv("airline.csv")

plot(airline$Passengers, xlab="year", ylab="monthly passengers",
     type="l", col=3, lwd=2, xaxt="n")
axis(1, at=(0:12) * 12, labels=1949:1961)

# ACF plot
acf(airline$Passengers, lag.max=100)

# Log-spaces
plot(log(airline$Passengers), xlab="year", 
     ylab="log monthly passengers",
     type="l", col=4, lwd=2, xaxt="n")
axis(1, at=(0:12)*12, labels=1949:1961)

# First log-log model.
n = nrow(airline)
t = seq(2, n)
logYt = tail(log(airline$Passengers), n-1)
logYt_1 = head(log(airline$Passengers), n-1)

sin12 = sin(2 * pi * t / 12)
cos12 = cos(2 * pi * t / 12)

airlm = lm(logYt ~ logYt_1 + t+ sin12+cos12 )

# Model fit
summary(airlm)
print(sprintf("AIC = %.2f", AIC(airlm)))

acf(airlm$residuals)

  # Model predictions
## pdf("airpred.pdf", width=7, height=5)
plot(log(airline$Passengers), xlab="year",
     ylab="log monthly passengers", type="l", col=4, lty=1,
     xaxt="n", lwd=2)
axis(1, at=(0:12)*12, labels=1949:1961)
lines(t, airlm$fitted, col=2, lwd=2)
legend("topleft", legend=c("data", "fitted"), lty=c(2,1), col=c(4,2))
## dev.off()

# look at the residuals!
par(mfrow=c(1,2))
plot(airlm$resid, xlab="year", ylab="residual", type="l",
     col=4, main="residuals in time",  xaxt="n", lwd=2)
axis(1, at=(0:12)*12, labels=1949:1961)
acf(airlm$resid, lwd=2)


## We find a month effect!
par(mar=rep(4, 4))
par(mfrow=c(1, 1))
boxplot(airlm$resid ~ airline$Month[t], xlab="month",
        ylab="residuals", col="yellow")
abline(h=0, lty=3)
# Introduce dummies?
## note that the dummies are indexed by 't' so that things line up properly
## i.e., mar|jun|jul|aug|dec|

# Gather everything we have in data frame.
AirDf = data.frame(logYt=logYt, logYt_1=logYt_1, 
                   cos12=cos12, sin12=sin12, t=t)

AirDf$holidays = airline$Month[t] %in% c(3,6,7,8,12) 
# 

AirDf$jan = airline$Month[t] %in% c(1)
AirDf$nov = airline$Month[t]==11
AirDf$jul = airline$Month[t]==7

# alternative
AirDf$isSummer = (airline$Month[t] %in% c(6, 7, 8))

plot(AirDf$cos12, type="l")
plot(AirDf$jan, type="b", pch=20, cex=0.3)

# Final model.
airlm = lm(logYt ~ ., data=AirDf)
summary(airlm)

# Final model predictions.
plot(log(airline$Passengers), xlab="year", ylab="log monthly passengers",
     type="l", col=4, lty=1, xaxt="n", lwd=2)
axis(1, at=(0:12)*12, labels=1949:1961)
lines(t, airlm$fitted, col=2, lwd=2)
legend("topleft", legend=c("data", "fitted"), lty=c(2,1), col=c(4,2))
## dev.off()

## look at the residuals
par(mfrow=c(1,2))
plot(airlm$resid, xlab="year", ylab="residual", type="l", col=4,
     main="residuals in time",  xaxt="n", lwd=2)
axis(1, at=(0:12)*12, labels=1949:1961)
acf(airlm$resid, lwd=2)
## dev.off()

# Let's do the 12-month model
AirDf_12 = data.frame(logYt=logYt, logYt_1=logYt_1, t=t)
mon = c("jan", "feb", "mar", "apr", "may", "jun", 
        "jul", "aug", "sep", "oct", "nov", "dec")
AirDf_12$month = as.factor(mon[airline$Month[t]])
airlm_12 = lm(logYt ~ ., data=AirDf_12)
# Plot predictions
plot(log(airline$Passengers), xlab="year", ylab="log monthly passengers",
     type="l", col=4, lty=2, xaxt="n", lwd=2)
axis(1, at=(0:12)*12, labels=1949:1961)
lines(t, airlm_12$fitted, col="magenta", lwd=2)
legend("topleft", legend=c("data", "fitted"), lty=c(2,1), col=c(4,"magenta"))

# Check AIC. Slight difference. 12-month model 
# probably fits better, but has more variables.
AIC(airlm)
AIC(airlm_12)


## Using packages
library(forecast)
y = ts(airline$Passengers, start=c(1949), end=c(1960), frequency=12)
out = decompose(y)
plot(out, lwd=3)  # not great for the random component 

y = ts(log(airline$Passengers), start=c(1949), end=c(1960), frequency=12)
out = decompose(y)
plot(out, lwd=3)  # better


## Compare models. De-trend first.
n = nrow(AirDf)
ntrain = as.integer(0.8*n)
ntest = n - ntrain
train_df = AirDf[seq(1, ntrain), ]
test_df = AirDf[seq(ntrain+1, n),]

x = seq(1, nrow(train_df))
reg = lm(logYt ~ x, train_df)
fit1 = auto.arima(reg$residuals, seasonal = T, lambda = BoxCox.lambda(train))
pred1 = forecast(fit2, ntest)$mean

# Model 2
fit_lm = lm(logYt ~. , data=train_df)  
pred2 = predict(fit_lm, newdata = test_df)
plot(test_df$logYt, type="l")
lines(pred2, col="red")
lines(pred1, col="blue")

sqrt(mean(sum(pred2 - test_df$logYt)^2))
sqrt(mean(sum(pred1 - test_df$logYt)^2))

# Walmart Data
rm(list = ls()) # clear workspace

require(ggplot2)
require(lubridate)
library(tidyverse)
library(zoo)

plot_ts = function(data.df) {
  plot(y, type="b", pch=20, xaxt="n") # sales
  I = seq(1, length(y), by=5)
  axis(1, at=I, labels=dates[I])
  ggplot(data.df, aes(x = SimpleDate, y = num)) +
    geom_line(aes(y = num, color = "Original"), size = 1) +
    geom_line(aes(y = rolling_mean, color = "Smoothed"), size = 1) +
    labs(title = "Monthly inspections",
         x = "Date",
         y = "Value") +
    theme_minimal()
}

wal = read.csv("walmart_train.csv")
wal$Date = as.Date(wal$Date, formar="%Y-%m-")
wal = wal %>% mutate(rolling_mean = 
                       rollmean(Weekly_Sales, k = 12, fill = NA, align = "center")) # yearly running avg.

ggplot(wal, aes(x = Date, y = Weekly_Sales)) +
  geom_line(aes(y = Weekly_Sales, color = "Original"), size = 1) +
  geom_line(aes(y = rolling_mean, color = "Smoothed"), size = 1) +
  scale_color_manual(values = c("Original" = "blue", "Smoothed" = "red")) + # Specify colors
  labs(color = "Legend") + # Legend label
  labs(title = "Weekly Sales",
       x = "Date",
       y = "Value") +
  theme_minimal()

library(dygraphs)
library(xts)
obj = xts(cbind(y1=wal$Weekly_Sales), order.by=wal$Date)
dygraph(obj)
dygraph(obj) %>% dyRangeSelector() %>% dySeries("y1", label = "Y1", strokeWidth = 3) 

#' Some observations:
#'  - Large peak around Thanksgiving and Christmas 2011 (these should be persistent)
#'  - Same in 2012.
#'  - Stable fluctuations throughout the year. Possibly higher mean levels in 2011 and 2012 ("year effects")
#'  A good model is probably
#'  Model:  Sales = PrevSales + Thanksgiving + Christmas + Year_effect
#'  

acf(wal$Weekly_Sales, 50)  # only lag-1 and lag-4 lags seem to be important => Simple model
# Not yearly periodicity. So, there are only Christmas/holiday effects, etc.

plot(wal$PrevWeekly_Sales, wal$Weekly_Sales) # strange pattern but should be expected since WeeklySales and Prev_WeeklySales are the same data (symmetric) 
#   Bottoom right points are sales following special events.
abline(0,1 , col="red")

#' 1. Let's start simple: Sales ~ PrevSales
simple = lm(Weekly_Sales ~ PrevWeekly_Sales, wal)
summary(simple) # highly significant lag-1 autocorrelation.
AIC(simple)
acf(simple$residuals) # autocorrelation persists

dat = wal$Date # save the date -- will be useful later.
wal$Date = NULL
wal = wal %>% mutate(month=month(dat), year=year(dat), day=day(dat))
head(wal)

# where is the peak?
wal[which.max(wal$Weekly_Sales),] # christmas eve.

wal2 = wal %>% filter(month==11)
wal2[which.max(wal2$Weekly_Sales),] # Thanksgiving

wal = wal %>% mutate(ChristmasEve = (month==12) & (day==24))
wal = wal %>% mutate(IsDecember = (month==12), IsThanksgiving = (month==11) & IsHoliday==T ) # add Thanksgiving

# 2. New model
fit = lm(Weekly_Sales ~ PrevWeekly_Sales + ChristmasEve + IsDecember + IsThanksgiving, wal)
summary(fit)
AIC(fit)

# Let's check the errors
boxplot(fit$residuals ~ wal$month) # January/Feb
abline(h=0, lty=3)
acf(fit$residuals) # monthly autocorrelation persists. e.g., High Dec sales, low Jan sales.

# Jan effect. 
wal = wal %>% mutate(IsJan = (month==1))
fit2 = lm(Weekly_Sales ~ PrevWeekly_Sales + ChristmasEve + IsDecember + IsThanksgiving+ IsJan, wal)
summary(fit2)
AIC(fit2)

plot(dat, fit2$residuals, type="b") # we can discern yearly periodicity. Also Dec/Jan high-low is not gone.

boxplot(fit2$residuals ~ wal$month) # Why is Feb underestimated?
abline(h=0, lty=3)

acf(fit2$residuals) # not great.

# What's up in February?
wal %>% filter(month==2) %>% group_by(day) %>% summarize(m=mean(Weekly_Sales))
I = which(wal$month==2)
boxplot(fit2$residuals[I] ~ wal$day[I]) # Feb residuals. Valentine's?
abline(h=0, lty=3)

wal = wal %>% mutate(IsFeb = (month==2) )
fit3 = lm(Weekly_Sales ~ PrevWeekly_Sales + ChristmasEve + IsDecember + IsThanksgiving+ IsJan + IsFeb + as.factor(year), wal)
summary(fit3)
AIC(fit3)

boxplot(fit3$residuals ~ wal$month) # Why is Feb underestimated?
abline(h=0, lty=3)
acf(fit3$residuals) # not great.

# Just add monthly effects 
fit4 = lm(Weekly_Sales ~ PrevWeekly_Sales + ChristmasEve + IsThanksgiving + as.factor(month), wal)
summary(fit4)
AIC(fit4) # Not better than before.
boxplot(fit4$residuals ~ wal$month) # Why is Feb underestimated?
abline(h=0, lty=3)

acf(fit4$residuals) # not great.

# Other ideas: Try log(Sales) ~ ..
#              Yearly periocity, 
#              Dec/Jan high-low is causing monthly periodicity.

# Exoplanets!
rm(list=ls())

peg = read.csv("51Pegb.txt", header = F, stringsAsFactors = F)
rv = t(apply(peg,  1, function(row) {
  s = as.numeric(strsplit(row, split=" ")[[1]])
  s = s[!is.na(s)]
}))
colnames(rv) = c("days", "val", "se")
rv = as.data.frame(rv)
rv$days = rv$days - min(rv$days)


head(rv)

ts = rv$days # observation times
Y = rv$val

plot(ts, Y, pch=20)

# H0: Y = non-periodic
# H1: Y = periodic (period?)

# Start simple.
# H0: Y = non-periodic
# H1: Y = periodicity with period=10 days.
k = 10
cos_k= cos(2*pi*ts/k); sin_k=sin(2*pi*ts/k)
# X = periodic predictors (week 8)
reg0 = lm(Y ~ 1)
reg1 = lm(Y ~ 1+ cos_k+sin_k)
anova(reg0, reg1)

# F-test: H0: beta1=beta2=0 => Y = is non-periodic
# F-test is testing my null of interest!
1 - pf(s$fstatistic[1], s$fstatistic[2], s$fstatistic[3])
# pvalue > 0.01 so we don't reject H0.


all_k = 10^seq(-1, 3, length.out=10000)
pval = sapply(all_k, function(k) {
  # 1. calculate periodic predictor
  X = cbind(cos_k= cos(2*pi*ts/k), sin_k=sin(2*pi*ts/k))
  
  # 2. Fit periodic model (OLS)
  reg1 = lm(Y ~ X)
  a = anova(reg0, reg1)
  a$`Pr(>F)`[2]
})

# Which periodicity has smallest p-value?
imin = which.min(pval)
all_k[imin] # 4.2322  days.

lp = pval[imin]
1 - exp(-lp)  # actual p-value=0.

# Use Bonferroni correction because we are testing 10,000 pvalues!
pval_bon = 0.01/10000  # 1 / million.

# Result: Period= 4.23 days has pvalue << Bonferroni-corrected threshold.
# We reject H0: Y  =periodic.

# 4.23 d is really the confirmed period of the first detected exoplanet.
#   "51 Pegasi b". (Nobel Prize in Physics, 2019)




