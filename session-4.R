#' 41100 Applied Regression Class
#' Panos Toulis, panos.toulis@chicagobooth.edu
#' R Review Session 4
#' 
rm(list=ls())

#' Task list
#' 1. Interaction formulas.
#' 2. log-log model - appropriate when things are linearly related on a multiplicative scale (or percentage)
#' 3. robust errors - standard errors that take heteroskedasticity into account
#' 4. Clustered errors simulation (optional, not testable)

# 1. Diagnostics on interaction model.
n = 1000 # datapoints
set.seed(41100)
# synthetic data = (y, x1, x2, x3)
x1 = runif(n)  # uniform distribution, [0,1]
x2 = runif(n) 
x3 = runif(n)

y = 30* x1*x3 - 10*x1*x2 + 0.2*rnorm(n) # real model: Y = x1*x3 - x1*x2

reg1 = lm(y ~ x1 + x2 + x3)  # wrong model (linear)
summary(reg1)                # significance captured.
par(mfrow=c(2, 2))
plot(reg1, pch=20) # diagnostic plots show some problems

reg3 = lm(y ~ x1 * x2 + x1 * x3)  # correct model.
summary(reg3)  #  terms: x1*x2, x1*x3
plot(reg3, pch=20)

# Understand the interaction formula
reg4 = lm(y ~ x1 * (x2+x3))  # same as above
summary(reg4)  # terms: x1*x2, x1*x3
plot(reg4, pch=20)

reg5 = lm(y ~ x1 * x2* x3) # includes terms from real model + x1*x2*x3
summary(reg5)  # terms: x1, x2, x3, x1*x2, x1*x3, x2*x3, x1*x2*x3
plot(reg5, pch=20)

reg6 = lm(y ~ (x1+x2+x3)^2)  # same as above.
summary(reg6)  # all cross-products, x1*x2, x1*x3, x2*x3
plot(reg6, pch=20)

# 2. Log-log: helpful to model complex multiplicative effects.
# y = x1^2 / x2 * ε   (true model)
rm(list=ls())
n = 500
x1 = 10*runif(n)
x2 = 10*runif(n) + 0.1
eps = 0.1*exp(rnorm(n, sd=0.1)) # log-normal errors
y = eps * x1^2 / x2   # multiplicative errors.  
                # Y = error * X1^2 / X2 = error* X1^2* X2^{-1} (complex formula)
par(mfrow=c(1,2))
plot(x1, y)
plot(x2, y)

reg = lm(y ~ x1 +x2) # Fit linear model (misspecified)
summary(reg)
par(mfrow=c(2,2))
plot(reg, pch=20)  # diagnostics horrible.

reg1 = lm(log(y) ~ log(x1) +log(x2)) # log-log model is a perfect it
summary(reg1)
plot(reg1, pch=20)  # (much) better.

# y = x1^2 / x2 * ε
# log(y) = log(x1^2 / x2 * ε)
# log(y) = log(x1^2) - log(x2) + log(ε) 
# log(y) = 2*log(x1) - log(x2) + ε'   (Linear model in the log-space).
#   sales ~ price
#   gdp ~ ... 
#   revenue ~ budget...

# constant variance.
library(car)
ncvTest(reg1) # constant variance is plausible.
shapiro.test(rstudent(reg1)) # normality is fine. All diagnostics look fine.

# 3. Robust errors: take heteroskedasticity (non-constant variance) into account
rm(list=ls())
library(tidyverse)
imdb = read.csv("imdb_large.csv", stringsAsFactors = T)
imdb = imdb %>% na.omit
fit = lm(log(gross) ~ log(budget), imdb) # Week 1,2
summary(fit) # slope = 0.82. Interpretation: 1% increase in budget leads 0.81% increase in revenue

confint(fit) # [0.76, 0.83]
plot(fit,pch=20) # bottom left plot shows there is heteroskedasticity in data
                # Residual plot is ok-ish. QQ-plot is off, much heavier tails.
              # Most likely, we need more X variables in the model.

# Test for heteroskedasticity
ncvTest(fit) # reject null of constant variance.

# Alternative test for heteroskedasticity
fit_cv = lm(fit$residuals^2 ~ log(imdb$budget) )
summary(fit_cv)   # we see significance.

library(lmtest)
library(sandwich)
# Compute robust standard errors under possible heteroskedasticity
# robust 95% CI
coefci(fit, vcov = vcovHC) # slightly wider than original --- accounts for heteroskedasticity.

robust_se = coeftest(fit, vcov=vcovHC)
robust_se           # estimate +- 2*se_robust = same as above.
                    # robust error is 0.028 > 0.0192 (standard OLS). Robust error is inflated.

# 4. Clustered errors simulation (optional, not testable)
par(mfrow=c(1, 1))
rm(list=ls())
set.seed(41100)
n = 100 # 100 observations
n1 = 0.90*n # 90 datapoints in cluster 1
n2 = 0.10*n # 10 datapoints in cluster 2
id = c(rep(1, n1), rep(2, n2))  # cluster ids
x = runif(n) + 1*(id==2) # X values

clust1_effect = rnorm(1) # cluster 1 effect
clust2_effect = rnorm(1)  # cluster 2 effect
eps_clust1 = rep(clust1_effect, n1) + 0.1*rnorm(n1) # errors in cluster 1 (correlated)
eps_clust2 = rep(clust2_effect, n2) + 0.1*rnorm(n2) # errors in cluster 2 (correlated)

# errors within cluster1 are correlated - cor(e1, e2) > 0 for random elements e1, e2 from cluster 1.
# errors within cluster 2 are correlated - cor(e1, e2) > 0 for random elements e1, e2 from cluster 2
# errors across cluster 1 and cluster 2 are not correlated 
      # cor(e1, e2) = 0 for random element e1 from cluster 1,  e2 from cluster 2.

eps = c(eps_clust1, eps_clust2) # total errors
y = -1 + 0*x + eps # regression model -- no relationship between Y,X
                   # Errors are correlated within clusters.


reg = lm(y ~ x)
summary(reg) # OLS finds strong effects.
confint(reg)
plot(x, y, pch=20, col=id,cex=1.5)

library(sandwich)
coefci(reg, vcov = vcovCL, cluster=id) # cluster robust errors.
# Clustered se = 0.225  >> 0.037 from OLS. 
# The t-value based on clustered se is 0.20288/0.225= 0.902 (not significant.)
# OLS mistakenly assumes that all data are iid, that's why it is so confident about the result.
# However, in this case there is strong correlation between datapoints.
# Intuition: "Effective sample" is smaller than 100.
