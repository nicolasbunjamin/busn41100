#' 41100 Applied Regression Class
#' Panos Toulis, panos.toulis@chicagobooth.edu
#' 
#' R Review Session 2
#' 
rm(list=ls())
## Task list

#' 1.  CDF, Sampling
#' The convention in R is as follows. If NN is the name of a distribution, then:
#' rNN() -- samples data
#' pNN() -- cumulative distribution function (CDF)
#' 
#' For example, say NN=normal, then:
x = rnorm(10000) # samples 1000 iid N(0, 1), standard normal random variables.
hist(x, breaks=100) # regular, bell shaped, mainly between (-2, 2)
pnorm(2) # Find P(Normal <= 2) # CDF function.
mean(x <= 2)  # should be close to pnorm(2) -- Why?. This may be useful for HW 2
summary(x)

# Can do the same with t distribution. Choose, say, df=5
x = rt(1000, df=5)  # sample from t_5. df = parameter in the t-distribution. Larger df -> closer to Normal.
# In the context of regression, the t statistic b1/s1 has n-p degrees of freedom. n=num datapoints. p=num betas.
hist(x, breaks=50)
pt(2, df=5)
mean(x <= 2) # similar to pt(2, df=5)
summary(x)

# 2. Understand p-value calculation.
size = c(.8,.9,1,1.1,1.4,1.4,1.5,1.6,1.8,2,2.4,2.5,2.7,3.2,3.5)  # X 
price = c(70,83,74,93,89,58,85,114,95,100,138,111,124,161,172)  # Y
reg0 = lm(price ~ size)
summary(reg0)
#' t-value for intercept is 4.28. What is its p-value?
#' Under the null (true_intercept = 0), tval ~ t_{13}

#' two_sided pvalue = P(>|t|) given by R. This is the same as..
#' two_sided = P(t13 >= |tval|) + P(t13 <= -|tval|) 
#'    (this is why R/Stata write "P(>|t|)")

# pvalue = right mass + left mass (annotate)
# Through simulation:
x = rt(10000001, df=13)
mean(x >= 4.276) + mean(x <= -4.276)

# Exact calculation
1-pt(4.276,df=13) + pt(-4.276, df=13)

hist(x, breaks=100)
abline(v = 4.276, col = "maroon", lwd = 2)
abline(v=-4.276,col="maroon",lwd=2)

#' 3. Understand standard errors (also in HW2, Problem 3)
#' 
#' Recall: std.error of estimator = sd(sampling distribution)
# Synthetic example.
set.seed(41100)
X = c(.8,.9,1,1.1,1.4,1.4,1.5,1.6,1.8,2,2.4,2.5,2.7,3.2,3.5) # house size
n = length(X)
beta0 = 40; beta1 = 37; sigma=10
Y = beta0 + beta1 * X + rnorm(n, sd=sigma) 

# Assume (X, Y) observed dataset.
reg0 = lm(Y ~ X)
summary(reg0)
s1 = summary(reg0)$coefficients[2,2] # = 2.74, standard error = estimate of sd(sampling distribution)
# To get s1, R just plugs-in an estimate of sigma in the eq. above. 
# The approximate formula from class:
sd(reg0$residuals) / sqrt(n*var(X)) # check this is similar to 2.743

# Here, we can actually simulate the sampling distribution
sampl = replicate(10000, {
  Y_other = beta0 + beta1 * X + rnorm(n, sd=sigma)
  reg = lm(Y_other ~ X)
  b1 = coef(reg)[2]  
  s1 = summary(reg)$coefficients[2,2] 
  b1
  # use (b1 - beta1)/s1 for HW2 
})

hist(sampl, breaks=100) # sampling distribution. We never get to see this, but math can tell us its features.
mean(sampl)  # approx. equal to beta1=37-- Connect to HW 2.
sd(sampl) #  real standard error = 3.108. 
          # OLS estimate slightly underestimates that due to randomness.
          # With large enough n, s1 should be very close to sd(sampl)


#' 4. Prediction intervals.
rm(list=ls())
attach(iris)
set.seed(41100)
# Will reduce data to 20 datapoints for illustration.
I = sample(1:150, size=20, replace=F) # 20 random datapoints.
Petal.Length = iris$Petal.Length[I]
Sepal.Length = iris$Sepal.Length[I]
# Data reduction done.

reg = lm(Petal.Length ~ Sepal.Length)
summary(reg)
# Predict Petal length for Sepal.Length = c(5.8, 12)
Xf = data.frame(Sepal.Length=c(5.8, 12))
pi = predict(reg, newdata = Xf, interval = "prediction") # for Y itself.

# pi: Column [1] = point prediction. Column [2] = left endpoint of prediction interval; Column [3] = right endpoint.
pi[,3] - pi[,2] # prediction interval lengths
# Why larger for second prediction?? (predicting out of sample)
summary(iris) # There are no examples of iris flowers with Sepal Length=12. 


# Visualize prediction interval.
Xf = data.frame(Sepal.Length=seq(0.5, 30, length.out=1000))
pi = predict(reg, newdata = Xf, interval = "prediction") # for Y itself.

plot(Xf$Sepal.Length,  pi[,1], type="l", col="blue", 
     main="prediction intervals", xlab="Xf", ylab="Yf")

lines(Xf$Sepal.Length, pi[,2], lty=3, col="gray", lwd=3)# lower endpoint
lines(Xf$Sepal.Length, pi[,3], lty=3, col="gray", lwd=3) # upper endpoint
# See how the intervals curve out.
# Where is the min? Around 6-7. This is actually the mean(X)
# i.e., 
mean(Sepal.Length) # 5.795
# Prediction intervals are smallest around average data point.

# 5. Bootstrap
rm(list=ls())
X = c(.8,.9,1,1.1,1.4,1.4,1.5,1.6,1.8,2,2.4,2.5,2.7,3.2,3.5)  # X 
Y = c(70,83,74,93,89,58,85,114,95,100,138,111,124,161,172)  # Y
reg = lm(Y~X)
b1 = coef(reg)[2]
confint(reg)
n = length(X)
# Bootstrap distribution of the OLS slope
boot = replicate(5000, {
  I = sample(1:n, size=n, replace=T)  # indices for resampled dataset.
  X_boot = X[I]
  Y_boot = Y[I]
  # Now (X_boot, Y_boot) is a bootstrap dataset.
  coef(lm(Y_boot ~ X_boot))[2]
})

# pretend boot= sampling distribution of LS slope.
se = sd(boot) # se = sd(bootstrap distribution). This is an estimate of s1 (standard error)
b1 + 2*c(-1, 1)*se  # Bootstrap 95% CI for β1.

