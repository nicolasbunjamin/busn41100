##  BUS 41100 Applied Regression.
## Suggested HW3 solutions -- Panos Toulis (panos.toulis@chicagobooth.edu)

######################################
# Q1. OLS mechanics
######################################
house = read.csv("Ames_house41100.csv")
house$Quality = factor(house$Quality)
mlr = lm(Price ~ TotalSF + Quality, house) 
coef(mlr)["TotalSF"]
# (a) The estimate of TotalSF is 48.26
# In houses with fixed quality, 1 additional sq ft is associated with a $48.2 increase in average price.

# (b) FWL
eY = residuals(lm(Price ~ Quality, house)) # Regression Y ~ X2 + X3 ... (Exclude X1=Income)
eX = residuals(lm(TotalSF ~ Quality, house)) # Regression X1 ~ X2  +X3.... 
coef(lm(eY ~ eX))[2]  # 48.26 Same result!! 

# Subgrouping interpretation
house_groups  = house %>% group_by(Quality) %>% summarize(nx=n(), vx=var(TotalSF), 
                                                         bx=coef(lm(Price ~ TotalSF))[2])
print(house_groups)
# (c) Subgroups with Quality=1 and Quality=2 have only 2 observations.

attach(house_groups)
w = (nx-1)*vx  # weights
w = w/sum(w)
which.max(w)
# (d) Larger weight to group 5 (Quality = 5)

# (e)
sum(w*bx)  # Exactly the same as 48.26

######################################
# Q2. A Marketing Exercise
######################################
rm(list=ls())
ad = read.csv("Advertising.csv")
reg = lm(sales ~ ., data=ad)
summary(reg)

#' (a) Estimates are roughtly the same as the SLRs except newspaper.
#' Residual standard error is always smaller than SLR because MLR is a superset
#' of each SLR; i.e., with MLR we can do at least as well as each SLR.
#' (b)
par(mfrow=c(1, 1))
plot(sales ~ TV, pch=20, data=ad, main="sales ~ TV expenditure")
abline(lm(sales ~ TV, data=ad), col="red", lwd=2)

# (c)
q = quantile(ad$radio, probs = c(0.25, 0.75))
ind = 1 + (ad$radio >= q[1]) + (ad$radio >= q[2])
RadioLevel = factor(c("low", "medium", "high")[ind])
plot(sales ~ TV, pch=20, data=ad, main="sales ~ TV expenditure", col=RadioLevel)
legend("topleft", legend=paste("Radio $", levels(RadioLevel)), fill=c(1, 2, 3), cex=0.7)
#' There are three subpopulations.
#' Each subpopulation has a different relationship of Sales ~ TV.
#' For example, when RadioLevel=low the relationship flattens out fast.
#' For high RadioLevel the relationship is much steeper.

# (d)
reg = lm(sales ~ newspaper + RadioLevel * TV, data=ad)
summary(reg)
#' We basically run three SLR for each RadioLevel.
#'  Line for RadioLevel=HIGH: Y = 7.16 + 0.01 * news + 0.067 * TV
#'  Line for RadioLevel=MEDIUM: Y = (7.16 - 0.36) + 0.01 * news + (0.067 - 0.021) * TV
#'  Line for RadioLevel=HIGH: Y = (7.16 - 0.36) + 0.01 * news + (0.067 - 0.044) * TV
#'  
#' No significant difference in the intercepts.
#' Significant differences in slopes. As RadioLevel increases slope goes up 
#' (note the LS estimates are negative but the baseline is RadioLevel = HIGH).
#' This is evidence for interaction between radio and TV expenditures.
#' The negative values are because the baseline RadioLevel is "high".

# (e) 
b = as.numeric(reg$coefficients)
abline(b[1], b[5], col="black", lwd=2) # high
abline(b[1] + b[4], b[5] + b[7], col="green", lwd=2)
abline(b[1] + b[3], b[5] + b[6], col="red", lwd=2)
#' There is strong evidence for interactions. It is better to do radio and TV 
#' advertising jointly. For example, if TV budget is fixed it may be worthwhile 
#' to increase expenditures in Radio advertising.

#' (f) The above regressions show that there are strong interactions 
#' between TV and Radio. So, it would be better to control this jointly.



######################################
# Q3. Infant nutrition
######################################
rm(list=ls())
nut =read.csv("nutrition.csv")

# When you repeat code, place it in its own function.
diagnostic_plots <- function(fit) {
  par(mfrow=c(1, 2))
  plot(woh ~ age, data=nut, pch=20)
  lines(nut$age, fit$fitted.values, col="blue", lwd=3, lty=3)
  plot(nut$age, fit$residuals, pch=20)
  abline(h=0, lty=3)
}

# (a)
fit = lm(woh ~ age, data=nut)
diagnostic_plots(fit)

#' Looks generally ok except for first observations.
#' This is a very bad residual plot. We see a parabolic shape which, however, 
#' is uneven left and right of the peak. We can add a quadratic term.

# (b)
nut$age2 = nut$age^2 
newfit = lm(woh ~ age + age2, data=nut)
diagnostic_plots(newfit)
# Still not good.

# (c)
Int = c(rep(1, 7), rep(0, 65)) 
# Int = 1 for first 7 elements, 0 for others.
finalfit = lm(woh ~ Int * age, data=nut)
diagnostic_plots(finalfit)
# (d) Great fit! Idea is known as splines.


######################################
# Q4. Insurance charges
######################################
rm(list=ls())
library(tidyverse)
par(mfrow=c(1, 1))
ins = read.csv("Insurance.csv", stringsAsFactors = T)
attach(ins)

# (a)
ins$BmiHigh = factor(bmi > median(bmi))

# (b)
reg = lm(charges ~ age * smoker * BmiHigh, data=ins)
summary(reg)
# Full model is
#' E(charges| ..)= β0 + β1*age + β2*1{smoker=yes} + β3*1{bmi=high}
#'                 β4*age*1{smoker=yes} + β5*age*1{bmi=high}
#'                β6*1{smoker=yes}*1{bmi=high}
#'                 β7*age*1{smoker=yes}*1{bmi=high}
#'
#' We created four subpopulations (smoker,low bmi),  (smoker high bmi)
#' (non-smoker, low bmi), (non-smoker, high bmi)
#' 
ins %>% group_by(smoker, BmiHigh) %>% summarize(num=n()) 
# smoker BmiHigh   num
# <fct>  <fct>   <int>
# 1 no     FALSE     536
# 2 no     TRUE      528
# 3 yes    FALSE     137
# 4 yes    TRUE      137

#(c)
# All the age coefficients are not significant. So all slopes are similar.

# (d) 
# The mean levels differ. Smokers have higher expenditures on average than non-smokers regardless of BMI.
# High BMI patients + smokers have higher mean expenses than the baseline as well. 

# GPT code for plotting.
library(ggplot2)

ins$group <- factor(paste(ins$smoker, ins$BmiHigh, sep = "_"), 
                    labels = c("Non-smoker, BMI Low", "Non-smoker, BMI High", 
                               "Smoker, BMI Low", "Smoker, BMI High"))

# Plot using ggplot2
ggplot(ins, aes(x = age, y = charges, color = group)) +
  geom_point(size = 3) +       # Scatter plot with point size 3
  labs(color = "Group") +      # Label the legend
  theme_minimal() +            # Use a minimal theme for clean look
  scale_color_manual(values = c("blue", "green", "red", "purple")) 



######################################
# Q5. Policy making
######################################
# (a)
ins = read.csv("Insurance.csv", stringsAsFactors = T)

reg = lm(charges ~.^2 , ins) # significant negative interaction between bmi and smoker.

bootstrap_US_population = function() {
  ins_boot = ins   # "bootstrap" dataset
  idx.smokers = which(ins$smoker=="yes")
  make_nonsmoker = sample(idx.smokers, size=round(0.01*length(idx.smokers)))
  ins_boot$smoker[make_nonsmoker] <- "no"  # make 1% of smokers into non-smokers
  
  pred = predict(reg, ins_boot) # make prediction of charges.
  mean(pred) # average 
}

y = replicate(1000, {
  bootstrap_US_population()
})

# (b) 
savings = mean(predict(reg, ins)) - mean(y) # $52 in savings / patient
savings * 50 # = $2.67 billion in cost savings in the US!

# (c) 
bootstrap_US_population = function(p) {
  I = sample(1:nrow(ins), replace=T)
  ins_boot = ins[I,]   # "bootstrap" dataset
  ins_boot$bmi <- (1-p/100)* ins_boot$bmi  # reduce bmi by p%
  pred = predict(reg, ins_boot) # make prediction of charges.
  mean(pred) # average 
}

y = replicate(5000, {
  bootstrap_US_population(0.55) # can play around with this number to see how savings change.
})

savings = mean(predict(reg, ins)) - mean(y)
savings * 50 # 0.55% reduction in bmi has similar effect to 1% reduction in smoking.
