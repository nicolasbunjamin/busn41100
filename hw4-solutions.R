##########################################################################
##	Class: BUS 41100 Applied Regression Analysis
##	Homework 4 solutions
##	Panagiotis (Panos) Toulis
##
##	Data files:
##		-transforms.csv
##		-nutrition.csv
##		-cheese.csv
##    -mfunds.csv 
##
##########################################################################

##################################################
## 	    	1. Residual Surrealism	 	##
##################################################
# How the data were created
# library(surreal)
# text_data <- surreal_text("Do you think that's air \n you are breathing now? - Morpheus.")
# model <- lm(y ~ ., data = text_data)
# par(mfrow=c(1,1))
# plot(model$fitted, model$resid, pch = 16, cex=0.5, main = "Custom Text in Residuals")
#   rm(list=ls())
dat = read.csv("unreal.csv")
head(dat)
fit = lm(y ~ ., data = dat)

summary(fit)
# (a) All variables are statistically significant!

hist(rstudent(fit)) # not N(0, 1)
# (b) Normality fails!! 

plot(fit$fitted.values, fit$residuals, pch=20, cex=0.6)
# (c) Best movie ever?

##################################################
## 	    	2. Transformations 	 	##
##################################################

dat = read.csv("df1.csv")
fit = lm(y~x,dat)
plot(residuals(fit) ~ x, dat) # clear pattern -> add x^2
x2 = dat$x^2 # transformation: x2 = x^2
fit = lm(y~x+x2,dat)
plot(residuals(fit) ~ x, dat)  # much better!

dat = read.csv("df2.csv")
fit = lm(y~x,dat)
plot(residuals(fit) ~ x, dat) # clear log pattern -> add log(x)
x2 = log(dat$x) # transformation: x2 = log(x)
fit = lm(y~x+x2,dat)
plot(residuals(fit) ~ x, dat)  # much better!

dat = read.csv("df3.csv")
fit = lm(y~x,dat)
plot(residuals(fit) ~ x, dat) # bands around x=3 -> add interactions
x2 = as.numeric(dat$x>3) # transformation: x2 = I(x>3)
fit = lm(y~x+x2,dat)
plot(residuals(fit) ~ x, dat)  # fixed!


##################################################
## 	    	3. Centering 	 	##
##################################################

# (a) The intercept is the predicted exam score when weekly study hours H equal zero.
#'    Zero study hours is unrealistic, so the intercept is practically meaningless.
#' (b)Now the intercept is the predicted exam score when Hc equals zero, which means H equals 10 (the average study time).
#'  This is more meaningful because it corresponds to a typical (average) student.
#'  
#'  (c) Similarly, it corresponds to C=0 (zero class size) which is meaningless.
#'  (d) Now the parameter corresponds to the effect of one additional hour study at average class size.


##################################################
## 	    	4. Cheese elasticity 	 	##
##################################################

rm(list=ls())
cheese = read.csv("cheese.csv")
ads = as.factor(cheese$disp)

## (a)
summary(lm(log(vol) ~ disp, data=cheese))
par(mfrow=c(1,2))
plot(ads, log(cheese$vol), col=7, ylab="log sales volume", xlab="display")
plot(ads, log(cheese$price), col=7, ylab="log price", xlab="display")
#' There is a clear effect of display on volume (p-value for test
#' of zero beta is <2.2e-16). 
#' However, the boxplots show that display ad campaigns tend to be associated 
#' with lower prices. Hence, we cannot know if the increased volume is 
#' caused by the advertisements or by price cuts.

## (b)
par(mfrow=c(1,1))
colors = c(4,2)
plot(log(cheese$price), log(cheese$vol), , xlab="log price",
     ylab="log volume", pch=20, cex=.5, col=colors[ads] )
legend("bottomleft", legend=c("No Display", "Ad Display"), fill=colors)
###
# p-value = p(|Z| < diff/sdiff) = .00062 is tiny, so we reject the null hypothesis
# of equal price elasticities.
###
# add the LS lines to the plot:
#abline(reg0, col=colors[1])
#abline(reg1, col=colors[2])
###
# here is how to do this test with a single regression:
# the coefficient on the interaction term log(price):disp is our 'diff' above and its
summary( lm(log(vol) ~ log(price)*ads, data=cheese) )


## (c)  
#' Interestingly, it seems that the disp=1 data shows a 
#' steeper price elasticity (See interaction slope -0.39.  
#' My guess at an explanation is that people who pay attention to display ads are more price sensitive than others.




##################################################
## 	    	5. mfunds 	 	##
##################################################
rm(list=ls())

mfund = read.csv("mfunds.csv")

Y = mfund$windsor
X = mfund$valmrkt

#(a) 
reg = lm(Y ~ X)
par(mfrow=c(2, 2))
plot(reg, pch=20)
#' Linearity seems fine. Normality fails.
#' Heteroskedasticity about ok. No major influential points.
#' 

# (b)
e = rstudent(reg)
par(mfrow=c(1, 1))
qqnorm(e, pch=20)
abline(0,1)
#' The normal QQ plot indicates that the errors in this regression are more
#' heavier-tailed than normal.
#' 

# (c) Shapiro-Wilk test
shapiro.test(e) # rejects normal data

# (d) Heteroskedasticity
library(car)
ncvTest(reg) # Does not reject, Constant variance is fine.

library(sandwich)
library(lmtest)
robust_se = vcovHC(reg)
coeftest(reg, robust_se) # robust errors = 0.037
coeftest(reg) # regular standard error for beta = 0.029
# not big difference

# (e)
Funds = mfund[,1:6]
apply(Funds, 2, function(y) {
  fit = lm(y~X)
  which.max(cooks.distance(reg))
})

#' datapoint 85 has largest Cooks distance for all assets. 
#' The funds don't move independently as they are subject to common market forces.
#' 


## Question 5 - trade
rm(list=ls())
library(dplyr)
trade = read.csv("trade.csv", stringsAsFactors = T)
head(trade)

# (a) 
nrow(trade) # 4,615 datapoints. Each datapoint corresponds to a pair of countries.

# (b) Many ways to do this
t1= trade %>% group_by(ccode1) %>% summarize(total_1=n(), total_trade1=sum(lvalue))
t2= trade %>% group_by(ccode2) %>% summarize(total_2=n(), total_trade2=sum(lvalue))
t1 %>% inner_join(t2, by = c("ccode1"="ccode2")) %>% 
       mutate(total=total_1+total_2, total_trade=total_trade1+ total_trade2) %>% 
      arrange(desc(total_trade)) # can change this to order by different metrics

#' Many countries have total 125 entries. 
#' Country "MAR" (Morocoo) has max total_1 (imports)and "AUS" (Australia) has max total_2. 
#' Many coutries tie for total number of entries.
#' USA has largest total trade volume.

# (c)
fit = lm(lvalue ~ . - ccode1 - ccode2 - cont1 - cont2, trade)
summary(fit)
# Yes, result is significant.

# (d) 
vif(fit) # All are near 1, so not too bad in terms of multicollinearity.
trade2 = trade %>% select(-c(ccode1, ccode2, cont1 , cont2, lvalue))
cor(trade2) # correlation of cu with other is at most 0.13.

# (e)
#' In a simplified form, the gravity model fits:
#'   Trade_ij = GDP_i * GDP_j / distance_ij
#'   If we take logs we obtain
#'     log(Trade_ij) = log(GDP_i) + log(GDP_j) - log(Distance_ij) ....
#'     
#'  This is exactly the type of model that we fit.
#'  
# (f)
library(lmtest)
library(sandwich)
robust_se = coeftest(fit, vcov = sandwich, cluster = c("ccode1", "ccode2"))
robust_se
#  We now allow the errors for observations with common countries (ccode1, ccode2) to be correlated.
# This reduces the effective sample size (=precision) and so our confidence intervals 
#   become wider.

# (g)
par(mfrow=c(2,2))
plot(fit, pch=trade$cu+1)

# We see that data with (cu=1) have much higher leverage than the data with cu=0.
#' This may be concerning because it indicates these datapoints are more influential in the regression.
# That said, in imbalaced data (many more points with cu=0 than cu=1) it is not 
#'  surprising to see an imbalance in leverage scores as well. 

