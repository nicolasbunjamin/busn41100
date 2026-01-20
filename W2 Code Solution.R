##########################################################################
##	Class: BUS 41100 Applied Regression Analysis
##	Week 2
##	Panos Toulis
##
##	Data files:
##		-Ames_house41100.csv Housing prices in Ames, Iowa.
##       Description https://www.kaggle.com/c/house-prices-advanced-regression-techniques/data        
##    -imdb_small.csv
##    -mfunds.csv -- Market data.
##########################################################################
rm(list=ls())

# Small housing data
size = c(.8,.9,1,1.1,1.4,1.4,1.5,1.6,1.8,2,2.4,2.5,2.7,3.2,3.5)
price = c(70,83,74,93,89,58,85,114,95,100,138,111,124,161,172)

plot(size, price, pch=20, cex=2)
ls_fit = lm(price ~ size)
abline(ls_fit, col="blue", lwd=2)


# Simulated study
rm(list=ls())  
load("params.rda")  
attach(params) # loads beta0, beta1, sigma (don't look! secret params)
X = c(.8,.9,1,1.1,1.4,1.4,1.5,1.6,1.8,2,2.4,2.5,2.7,3.2,3.5)
n = length(X) 
# Create one dataset.
epsilon = rnorm(n, sd=sigma) # sample errors~N(0, sigma^2)
Y = beta0 + beta1 * X + epsilon #(X,Y) is one dataset.

# Plot LS for 9 random datasets.
par(mfrow=c(3, 3))
for(i in 1:9) {
  epsilon = rnorm(n, sd=sigma) # sample errors~N(0, sigma^2)
  Y_i = beta0 + beta1 * X + epsilon # (X,Y) is one dataset.
  plot(X, Y_i, pch=20, cex=2)
  abline(lm(Y_i ~ X), col="blue", lwd=2)
  abline(beta0, beta1, col="red", lwd=2) # true line
}
# See that LS line changes. True line is fixed.

# From ChatGPT
#' Prompt: 
#' In R, I have a fixed vector X. Generate outcomes (Y) through a simple linear regression model. 
#' Do this 9 times with the same X, plot the data in a 3x3 grid and overlay the least squares line with color 
#' blue for each plot and the true regression line with color red.
#' 
#' Output:
# Create a true regression line (for visualization)
true_slope <- 2
true_intercept <- 1
true_Y <- true_slope * X + true_intercept

# Initialize a 3x3 grid of plots
par(mfrow = c(3, 3))

# Generate outcomes (Y) and plot for 9 different models
for (i in 1:9) {
  # Generate random noise for Y
  noise <- rnorm(length(X))
  
  # Create Y based on the true regression line with noise
  Y <- true_Y + noise
  
  # Fit a linear regression model
  model <- lm(Y ~ X)
  
  # Predict Y values using the model
  Y_pred <- predict(model)
  
  # Create a new plot for each iteration
  plot(X, Y, col = 'blue', pch = 20, xlab = 'X', ylab = 'Y', main = paste('Plot', i))
  
  # Overlay the least squares line in blue
  abline(model, col = 'blue')
  
  # Overlay the true regression line in red
  lines(X, true_Y, col = 'red')
}


# Simulation: Generating the sampling distribution
rm(list=ls())
load("params.rda")
attach(params)
X = c(.8,.9,1,1.1,1.4,1.4,1.5,1.6,1.8,2,2.4,2.5,2.7,3.2,3.5)
n = length(X) 
b1_sampl = replicate(5000, {
  eps = rnorm(n, sd=sigma) # sample error 
  Y = beta0 + beta1*X + eps # (X,Y)is one dataset
  reg = lm(Y ~ X)
  coef(reg)[2]
})

par(mfrow=c(1, 1))
hist(b1_sampl, breaks=50, col="blue", main="sampling distribution of LS slope")
abline(v=beta1, col="red", lwd=3)

#' Prompt: For 1000 repetitions, sample outcomes (Y) , 
#' then run least squares and save the slope coefficient. 
#' Then plot a histogram of these coefficients with color blue and mark with a red vertical line the true slope coefficient.
# Using ChatGPT
num_repetitions <- 1000

# Create vectors to store the slope coefficients
slope_coefficients <- numeric(num_repetitions)

# True slope coefficient
true_slope <- 2

# Perform the repetitions
for (i in 1:num_repetitions) {
  # Generate random noise for Y
  noise <- rnorm(length(X))
  
  # Create Y based on the true regression line with noise
  Y <- true_slope * X + noise
  
  # Fit a linear regression model
  model <- lm(Y ~ X)
  
  # Save the slope coefficient
  slope_coefficients[i] <- coef(model)[2]
}

# Plot a histogram of the slope coefficients
hist(slope_coefficients, col = 'blue', main = 'Histogram of Slope Coefficients', breaks=50)
abline(v = true_slope, col = 'red', lwd = 2)


# This is to illustrate the effect of various parameters on the sampling distribution
Plot_Sampling_Distribution = function(num_houses, 
                                      true_beta0, 
                                      true_beta1, true_sigma, 
                                      s_x=0.8) {
  # Sampling distributions
  # Just simulate some house sizes.
  X = runif(num_houses, min=0.5, max=3.5)
  X = s_x * X/sd(X)
  # This code forces X to have num_houses observations, 
  # and has sd() equal to s_x.
  
  b1_s = replicate(1000, {
    eps = rnorm(num_houses, sd=true_sigma) # sample error 
    Y = true_beta0 + true_beta1*X + eps # (X,Y)is one dataset
    reg = lm(Y ~ X)
    return(coef(reg)[2]) # gets the slope
  })
  # b1_s = sampling distribution of LS slope
  par(mfrow=c(1, 1))
  hist(b1_s, breaks=20, xlab="b1", main="sampling distr. b1", xlim=c(10, 50))
  abline(v=true_beta1, col="red", lwd=3)
}

# 
Plot_Sampling_Distribution(num_houses=10, beta0, beta1, sigma)

# > Sampling distribution with reduced noise?
Plot_Sampling_Distribution(num_houses=10, beta0, beta1, sigma/2)
# It narrowed! More precision.

# > Sampling distribution with more data?
Plot_Sampling_Distribution(num_houses=100, beta0, beta1, sigma)
# Narrowed again! More precision.

# Can also play with s_x^2. Just reduce spread of X.
# Reduce s_x by 50%. 
Plot_Sampling_Distribution(num_houses=100, beta0, beta1, sigma, s_x=0.5)
# Sampling distribution got wider! Less precision.


# Test theoretical result.
# (b1-beta1) / s1 should look like a N(0, 1) (t_{n-2} to be precise)
rm(list=ls())
X = c(.8,.9,1,1.1,1.4,1.4,1.5,1.6,1.8,2,2.4,2.5,2.7,3.2,3.5)
n = length(X) 
b1_s = replicate(5000, {
  eps = rnorm(n, sd=sigma) # sample error 
  Y = beta0 + beta1*X + eps # (X,Y)is one dataset
  reg = lm(Y ~ X)
  
  s1 = summary(reg)$coefficients[2,2] # std error
  b1 = coef(reg)[2] # slope
  (b1-beta1) / s1
})

hist(b1_s , breaks=50, freq=F, col="blue", main="standardized sampling distr.")
x = seq(-4, 4, length.out=2000)
lines(x, dt(x, df=n-2), col="red", lw=5)

# This should look like a t_{n-2}
# To check we can overlay the density of t_{n-2}
x_vals = seq(-4, 3, length.out=1000)
y_vals = sapply(x_vals, function(i) dt(i, df=n-2))
lines(x_vals, y_vals, col="red", lwd=3)
# Perfect match between empirical and theoretical density.

# Hypothesis testing 
rm(list=ls())
par(mar=rep(5, 4))
x = seq(-5, 5, length.out=5000)
plot(x, dnorm(x), type="l", lwd=4, ylab="values", main="", xlab="")
text(3, .35, "null distribution of T", cex=2.)

segments(0.8, -0.1, 0.8, 0.05, col="blue", lwd=4)
text(0.0, 0.04, "T (obs.)", cex=2, col="blue")

segments(2.2, -0.1, 2.2, 0.05, col="blue", lwd=4)
text(1.4, 0.04, "T (obs.)", cex=2, col="blue")


x1 = seq(2.2, 5, length.out=1000)
y1 = dnorm(x1)
polygon(c(x1, rev(x1)), c(y1, rep(0, length(x1))), col="yellow")

segments(-2.2, -0.1, -2.2, 0.05, col="blue", lwd=4)
x1 = seq(-5, -2.2, length.out=1000)
y1 = dnorm(x1)
polygon(c(x1, rev(x1)), c(y1, rep(0, length(x1))), col="yellow")

## DYI p-value
imdb = read.csv("imdb_small.csv")
fit = lm(gross ~ budget, data=imdb)

b1 = coef(fit)[2] # LS slope
s1 = summary(fit)$coefficients[2,2] # standard error
Tobs = b1/s1 # test statistic
n = nrow(imdb) # num. of datapoints
2*pt(-abs(Tobs), df=n-2)
  
rm(list=ls())  
load("params.rda")  
attach(params) # 
X = c(.8,.9,1,1.1,1.4,1.4,1.5,1.6,1.8,2,2.4,2.5,2.7,3.2,3.5)
n = length(X)

# Confidence Interval
rej = replicate(1e4, {
  Y = beta0 + 0 * X + rnorm(n, sd=sigma)
  reg = lm(Y ~ X)
  pval = summary(reg)$coefficients[2,4]
  (pval <= 0.05)
})

mean(rej) # should be near 5%


# Prob reject a true null
rm(list=ls())  
load("params.rda")  
attach(params) # 
X = c(.8,.9,1,1.1,1.4,1.4,1.5,1.6,1.8,2,2.4,2.5,2.7,3.2,3.5)
n = length(X)

# Confidence Interval
covers = replicate(1e4, {
  Y = beta0 + beta1 * X + rnorm(n, sd=sigma)
  reg = lm(Y ~ X)
  s1 = summary(reg)$coefficients[2, 2]  # std.error
  b1 = as.numeric(reg$coefficients[2]) # LS slope
  k = qt(.975, df=n-2) # k
  ci_left = b1 - k * s1   # left ci endpoint
  ci_right = b1 + k * s1   # right endpoint
  # check if CI contains true beta1
  (beta1 <= ci_right) & (beta1 >= ci_left )
})

mean(covers)

# use confint()
covers = replicate(1e4, {
  Y = beta0 + beta1 * X + rnorm(n, sd=sigma)
  reg = lm(Y ~ X)
  ci = confint(reg)
  # check if CI contains true beta1
  (beta1 <= ci[2,2]) & (beta1 >= ci[2,1])
})

mean(covers)

## Using ChatGPT
#' Prompt: For 1000 repetitions, sample outcomes (Y) , then run least squares and check 
#' whether the true parameter is inside the 95% confidence interval from confint(). 
#' Then print the % of times that the true parameter was inside the interval.
#' 
#' Output
num_repetitions <- 1000

# Initialize a counter for true parameter inside the interval
inside_interval_count <- 0

# True slope coefficient and standard error
true_slope <- 2
true_standard_error <- 1  # You can adjust this value

# Perform the repetitions
for (i in 1:num_repetitions) {
  # Generate random noise for Y
  noise <- rnorm(length(X), mean = 0, sd = true_standard_error)
  
  # Create Y based on the true regression line with noise
  Y <- true_slope * X + noise
  
  # Fit a linear regression model
  model <- lm(Y ~ X)
  
  # Calculate the 95% confidence interval for the slope coefficient
  conf_interval <- confint(model)[2, ]
  
  # Check if the true parameter is inside the confidence interval
  if (true_slope >= conf_interval[1] && true_slope <= conf_interval[2]) {
    inside_interval_count <- inside_interval_count + 1
  }
}

# Calculate the percentage of times the true parameter was inside the interval
percentage_inside_interval <- (inside_interval_count / num_repetitions) * 100

# Print the result
cat("Percentage of times the true parameter was inside the interval:", percentage_inside_interval, "%\n")


# Housing data.
house = read.csv("Ames_house41100.csv")
ols = lm(Price ~ TotalSF, data=house)
summary(ols)


# IMDB
rm(list=ls())
imdb = read.csv("imdb_small.csv")
reg = lm(gross ~ budget, data=imdb)
summary(reg)

confint(reg)
# 2.5 %       97.5 %
# (Intercept) -8.762484e+06 2.563252e+07
# budget       5.819762e-01 1.061225e+00

#' (1) Zero-dollar budget idea does not hold up. Intercept could be negative!
#' (2) *** in slope means that we strongly reject β1=0. There is correlation between revenue ~ budget.
#' (3) Standard error is too large. This is roughly equal to var(residuals). 
#'   So, it indicates that the linear fit is bad.


## CAPM example
rm(list=ls())
mfund = read.csv("mfunds.csv")
mu = apply(mfund, 2, mean)
stdev = apply(mfund, 2, sd)
plot(mu, stdev, col=0)
text(x=mu, y=stdev, labels=names(mfund), col=4)

windsor.reg = lm(windsor ~ valmrkt, mfund)
plot(windsor ~ valmrkt, mfund, pch=20)
abline(windsor.reg, col="blue")

summary(windsor.reg)
# R_At = 0.0036 + 0.935* Market. LS
# SLR: R_At = alpha+beta*Market+ error
# What alpha, beta?
# Test whether alpha=0
confint(windsor.reg, level=0.95)


# Prediction Intervals.
house = read.csv("Ames_house41100.csv")
ols = lm(Price ~ TotalSF, data=house)
Xf = data.frame(TotalSF=c(1000, 2000, 3000))
predict(ols, newdata = Xf, interval="prediction")

## Movie example
rm(list=ls())
imdb = read.csv("imdb_small.csv")
ols = lm(gross ~ budget, data=imdb)
summary(ols)
# Y^ = 8.4mil + 0.821*budget
# LS : budget=0  then Y^ = 8.4mil (0, or 10mil, -5mil)
confint(ols)

Xf = data.frame(budget=10^6*c(1, 50, 0)) ## 0 budget films?
predict(ols, newdata = Xf, interval="prediction" , level = .99)


## Resampling methods.
rm(list=ls())
load("params.rda")  
attach(params) # loads beta0, beta1, sigma (don't look! secret params)
X = c(.8,.9,1,1.1,1.4,1.4,1.5,1.6,1.8,2,2.4,2.5,2.7,3.2,3.5)
n = length(X) 
# Create one dataset.
epsilon = rnorm(n, sd=sigma) # sample errors~N(0, sigma^2)
Y = beta0 + beta1 * X + epsilon #(X,Y) is one dataset.

reg = lm(Y ~ X)
confint(reg)
b1 = coef(reg)[2]
# Bootstrap
boot = replicate(5000, {
  I = sample(1:n, size=n, replace=T)  # indices for resampled dataset.
  Xb = X[I]
  Yb = Y[I]
  # Now (X_boot, Y_boot) is a bootstrap dataset.
  coef(lm(Yb ~ Xb))[2]
})

se_1 = sd(boot)
b1 + 2*c(-1, 1)*se_1  # Bootstrap 95% CI for β1.

# Another version of bootstrap: Residual bootstrap 
# Idea: bootstrap the OLS residuals.
e = reg$residuals ## residuals
yhat = reg$fitted.values# Y^

boot = replicate(5000, {
  Y_boot = yhat + sample(e)
  # Now (X_boot, Y_boot) is a bootstrap dataset.
  coef(lm(Y_boot ~ X))[2]
})

se_1 = sd(boot)
b1 + 2*c(-1, 1)*se_1  # Residual Bootstrap 95% CI for β1.

# Bootstrap on the IMDB dataset.
rm(list=ls())
imdb = read.csv("imdb_small.csv")
ols = lm(gross ~ budget, data=imdb)
summary(ols)
pi = predict(ols, newdata=data.frame(budget=0), interval="prediction") # prediction interval for budget=0

Xf = 0
Yf = predict(ols, newdata=data.frame(budget=0)) # 8.4 mil is Y^ prediction for budget=0 (same as intercept)
# Let's use boostrap
I = 1:nrow(imdb)
boot = replicate(5000, {
  imdb_new = imdb[sample(I, replace = T),]
  ols_new = lm(gross ~ budget, data=imdb_new) # make sure you use the bootstrap dataset!
  predict(ols, newdata=data.frame(budget=0))
})
