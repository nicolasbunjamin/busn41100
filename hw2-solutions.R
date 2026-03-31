##  BUS 41100 Applied Regression.
## Suggested HW2 solutions -- Panos Toulis (panos.toulis@chicagobooth.edu)

rm(list=ls())
## Q1 -- Basics of SLR
# Y = 10 + 0.5*X + e, e ~ N(0,1)
#' (a) β0=10, β1=0.5, σ^2 = 1.
#' (b) E(Y|X=0) = E(10 + ε|Χ=0) = 10.
#'     
#' (c) If X=2, then Y = 11 + epsilon. Thus, P(Y > 10) = P(epsilon > -1).
#' The last probability is based on a standard known distribution. 
#' Solution #1: Use the cumulative distribution:
1-pnorm(-1)
#' Solution #2: Simulate. 
epsilon = rnorm(1e6)  # Sample 100,000 standard normals, then check how many are >-1
print(sprintf("Roughly %.2f%% is the probability that Y is > 10",  100*mean(epsilon > -1)))
# Very close to number from Solution 1 but slightly off due to simulation error.


## Q2. Salary dataset
salary = read.csv("Salary_dataset.csv")
nrow(salary) # 30 datapoints
head(salary)

# (a)
plot(Salary ~ YearsExperience, salary) # linear relationship is very plausible.

# (b)
# Model : Salary = beta0 + beta1 * Years + epsilon
# beta1 = Average change in Salart ($) for one year increase in experience.

# (c)
fit = lm(Salary ~ YearsExperience, salary)
summary(fit)
# Experience is definitely statistically significant (PVAL < 1e-16)
confint(fit) # 8674.119 10225.81

# (d)
Xf = data.frame(YearsExperience=10)
predict(fit, Xf, interval = "prediction")
#' The predicted salary is in [106k, 131k] so at least 40k more than the current salary.
#' It would be a good idea to stay in the current position due to the large salary return-on-experience.

# Q3 -- Sampling distributions
#' 
rm(list=ls())
X = rnorm(100)
beta0 = 2
beta1 = 5
sigma = 2

#' (a)
Y = beta0 + beta1 * X + rnorm(100, sd=sigma)
fit = lm(Y ~ X)
summary(fit)
#' My estimates of (beta0, beta1) = (2.172, 5.509). Residual std error = 1.98
# These values are different from the true ones (but close) because of sampling error.

#' (b)
nreps = 1000
b.sampl = t(replicate(nreps, {
  Y = beta0 + beta1 * X + rnorm(100, sd=sigma)
  fit = lm(Y ~ X)
  coef(fit)
}))
colnames(b.sampl) = c("intercept", "slope")
# Column 1 of b
par(mfrow=c(1, 2))
hist(b.sampl[,"intercept"], breaks=10, xlab="b0",
     main="Sampling distr. of intercept") # hist of b0
abline(v=beta0, lwd=2, col="red")
hist(b.sampl[, "slope"], breaks=10, xlab="b1") # hist of b1
abline(v=beta1, lwd=2, col="red")

# (c)
b1 = replicate(1000, {
  Y = beta0 + beta1 * X + rnorm(100, sd=sigma)
  fit = lm(Y ~ X)
  s1 = summary(fit)$coefficients[2,2] # standard error
  (coef(fit)[2] - beta1) / s1
})
par(mfrow=c(1, 1))
hist(b1, freq=F)
z = seq(min(b1), max(b1), length.out=1000)
lines(z, dt(z, df=98), col="red")  # super-impose a t_98 (basically a standard normal.)

#' Q4. Zillow Offers
rm(list=ls())
library(dplyr)

# (a) SLR model
house = read.csv("Ames_house41100.csv")
fit = lm(Price ~ Quality, data=house) # model
summary(fit)
# We reject the null that beta_Quality = 0.
plot(Price ~ Quality, house)
confint(fit) # ~40k to 43k for 1 unit of quality.

# (b)
fixer_uppers = house %>% filter(Quality <= 5) %>% select(Quality, Price)
nrow(fixer_uppers) # 459 houses of this type.
mean(fixer_uppers$Quality) # 4.6 is the average quality

# (c) 
Xf = fixer_uppers %>% select(Quality) %>% mutate(Quality=Quality+3)  # quality+ 3
P = fixer_uppers$Price                                         # original prices
P_new = predict(fit, newdata=Xf, interval="prediction")       # new prices

# (d)
sum(P_new[,1] - P) / 1e6 # 54 mil. predicted profit
sum(P_new[,2] - P) / 1e6 # 15 mil.(lower end of pred profit)


# (e) Labor model
T_wait = 0.1 # wait time to find labor
T_labor = 2 # 2 months of work
labor_cost = 10000 # cost of labor/mon
maint_cost = 300 # maintenance cost/mon
T_sell = 6 # 6 months to sell

a = P_new[,1] - labor_cost*T_labor - maint_cost*(T_wait + T_sell + T_labor) - P # profit estimate
sum(a) /1e6# 43 mil. is new profit. 20% lower than original estimate

x = sum(P_new[,2]  - labor_cost*T_labor - maint_cost*(T_wait + T_sell + T_labor) - P ) 
x/1e6 # ~5 mil. conservative profit estimate, down from 15mil. 

#' By including a more realistic scenario of the labor/construction market, our profit 
#'  estimates were drastically reduced.


# (f) 
L = 5    # Total crews.
T_wait_new = c()
cnt = 1
while(length(T_wait_new) < length(P) ) {
  T_wait_new = c(T_wait_new, cnt*rep(T_wait, L) + (cnt-1)*rep(T_labor, L) )
  cnt = cnt + 1 
}
T_wait_new = head(T_wait_new, length(P))
# First L=5 numbers should be T_wait=0.1, then the next 5 should be 2*T_wait + T_labor = 2.2, etc.
T_wait_new  #we see the times are 0.1, 0.1, ... then 2.2 2.2 2.2, ... as they should be.

a = P_new[,1] - labor_cost*T_labor - maint_cost*(T_wait_new + T_sell + T_labor) - P # profit estimate
sum(a) /1e6 # 30.6 mil predicted profit. Even lower than before. 

a = P_new[,2] - labor_cost*T_labor - maint_cost*(T_wait_new + T_sell + T_labor) - P # profit estimate
sum(a) /1e6 # Conservative estimate of profit is now negative. 
#' While this is the lower end of the prediction interval, it is still a plausible prediction. 
#' That's concerning because we *cannot* say with 95% confidence that our profit will be positive. 
#' So, a more realistic labor market model + construction schedule extinguished our initial profit projections.


# (g)
T_sell_new = 3*T_sell # what if T_sell was increased by 3x because of increased supply? (could be worse)
profit3 = P_new[,1]  - labor_cost*T_labor - maint_cost*(T_wait_new + T_sell_new + T_labor) - P # profit estimate
sum(profit3) /1e6 # Increased time to sell reduces profit further.

# (h) #' The lesson is that models like MLR are only "crunching numbers", they are not aware 
#' of the context and the real-world constraints (such as labor costs, waiting times, etc.)
#' When translating MLR predictions to business decisions , we should take into account 
#' real-world business constraints.

# Q5
rm(list=ls())
astro = read.csv("hubble.csv")
# Here, we model the speed of galaxies (y) moving away from earth and their distance (X). Hubble’s law suggests that these two quantities are proportional to each other. So, the OLS model above is a good choice. Using lm we calculate

fit = lm(velocity ~ distance, astro) 
summary(fit) # slope is highly significant
confint(fit)

# Bootstrap
sampl.boot = replicate(5000, {
  I = sample(1:nrow(astro), size=nrow(astro), replace=T)
  astro_new = astro[I,]
  fit = lm(velocity ~ distance, astro_new) 
  coef(fit)[2]
})

se = sd(sampl.boot)
76 + 2*c(-1,1)*se # Bootstrap CI is very similar to the CI from regression.
