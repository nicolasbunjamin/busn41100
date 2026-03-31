#' BUS 41100 - Applied Regression Analysis
#' Week 9 - Experimentation and Causal Inference
#' Panos Toulis, panos.toulis@chicagoobooth.edum
#' University of Chicago, Booth School of Business


rm(list=ls())
source("../../resources/functions.R")
options(digits=4)


#########################
# Server posture experiment
#########################

# install.packages("experimentr") -- Social experiment data.
# https://cran.r-project.org/web/packages/experimentr/experimentr.pdf
# https://ecommons.cornell.edu/handle/1813/71555
library(experimentr)
head(lynn) 
summary(lynn) # server posture data
lynn$groupsize = factor(lynn$groupsize)

# SLR: Y ~ D
fit1 = lm(tip ~ crouch, lynn)
summary(fit1)
confint(fit1)

# MLR: Y ~ D + X
fit2 = lm(tip ~ crouch + groupsize+ daytime + paid_by_credit_card, lynn)
summary(fit2) # crouch still important but estimate changed slightly.
fit2b = lm(tip ~ ., lynn)
summary(fit2b) 

# Check balance. 
fit3 = glm(crouch ~ . - tip, lynn, family="binomial")
summary(fit3) # No X predicts treatment. Looks well balanced.

# Heterogeneity
fit = lm(tip ~ crouch * (groupsize + daytime + paid_by_credit_card + bill), lynn)
summary(fit)
# NOTE: 0.239 is not the ATE. To recover this:
y1 = predict(fit, newdata= lynn %>% mutate(crouch=1))
y0 = predict(fit, newdata= lynn %>% mutate(crouch=0))
mean(y1-y0) # ATE from interaction model.

lynn %>% group_by(groupsize, crouch) %>% summarize(n=n(), m=mean(tip), b=mean(bill))
# small sample sizes for group size=5,6.



########################################
# Store promotion data
########################################
ibm = read.csv("ibm_marketing_proc.csv", stringsAsFactors = TRUE)
head(ibm)
fit = lm(Sales ~ Promotion + AgeOfStore + MarketSize, ibm)
summary(fit) 
# Promotion seems to work and is close to statistical significance (pval=0.052)
# Could be tempted to assume that Promotion is worth it given the large positive  benefit.

# Propensity scores.
fit = glm(Promotion ~. - Sales,ibm,family="binomial")
summary(fit)

#' Clearly Age of store is correlated with Promotion. 
#' Older stores had higher propensity to run the promotion. 
ps = fit$fitted.values # estimated propensity scores.
summary(ps)

# Weighted least squares
D = ibm$Promotion
Y = ibm$Sales
H2 = D/ps + (1-D)/(1-ps)
mean(H2*D) # should be close to 1
mean(H2*(1-D)) # should be close to 1

fit = lm(Y ~ D, weights = H2) # WLS
summary(fit)

confint(fit) # still no significance. And large confidence interval.

library(sandwich)
library(lmtest)
coeftest(fit, vcov = vcovHC(fit, type = "HC1")) # no significance


# DML, CF
# Use causal forests.
ibm = read.csv("ibm_marketing_proc.csv", stringsAsFactors = TRUE)
head(ibm)
library(grf)
df = na.omit(ibm)

X = model.matrix(~ MarketSize + AgeOfStore - 1, data = df)
# Treatment and outcome
W = as.integer(df$Promotion)   # binary treatment
Y = as.numeric(df$Sales)       # outcome

# Check treatment is binary
stopifnot(all(W %in% c(0, 1)))
set.seed(123)
cf = causal_forest(X, Y, W, num.trees = 2000)

ate = average_treatment_effect(cf, target.sample = "all")
ate # ATE = 3.86. not significant.

# Estimate HTEs.
tau_hat = predict(cf)$predictions
hist(tau_hat, breaks=30)

# Subgroup average effects.
df$tau_hat = tau_hat
aggregate(tau_hat ~ MarketSize, data = df, mean)

# Treatment policy
treatment_policy = ifelse(tau_hat > 0, 1, 0)
# Estimated value of this policy
mean(Y[treatment_policy == W])

# If we want to plot some results.
library(rpart)
library(rpart.plot)
# Fit a simple regression tree predicting Sales
tree = rpart(Sales ~ MarketSize + AgeOfStore + Promotion,
             data = df,
             method = "anova")

# Plot the tree
rpart.plot(tree, type = 2, extra = 101)

########################################
# Prime card example
########################################
prime = read.csv("prime_card2.csv")
#' pv = purchase volume is the outcome.
#' prime_eligible = treatment assigned randomly by company
#' prime_card = treatment actually received.

# 
prime %>% filter(prime_eligible==0, prime_card==1) # empty. Cannot sign up for card if not eligible.
# This is known as one-sided noncompliance.

prime %>% filter(prime_eligible==1, prime_card==0) # Units assigned to card but did not sign up.
# These units are "never-takers" (no defiers here due to one-sided noncompliance.)

prime %>% group_by(prime_eligible,prime_card) %>% summarize(num=n()) # 


# Check whether prime_eligible is indeed randomized.
# Note that (prime_card, pv) are both outcomes and may depend on prime_eligible.
summary(glm(prime_eligible ~ income + age + credit_score, prime, family="binomial")) # remove outcomes from this regression
# No significance. Good.

# 1. Naive analysis. Y ~ D + X
options(digits=2)
summary(lm(pv ~ prime_card + age + income, prime))
confint(lm(pv ~ prime_card + age + income, prime)) # $980-1100 is the 95% CI from MLR
# Effect from this MLR is $1040. However, this is *not* a valid causal estimate.
# Treatment received (prime_card) was not randomized.

# 2. Intent-to-Treat analysis. Y ~ Z
summary(lm(pv ~ prime_eligible, prime)) 

summary(lm(pv ~ prime_eligible + age + income + credit_score, prime))
# Effect = +$598 per year on average. This is the effect of being *assigned* to eligilibility for prime card.
#  It does not capture the effect of the prime card itself.

# Other ITT specifications
fit = lm(pv ~ prime_eligible*(age + income), prime)
summary(fit)
# Compare Y(1)- Y(0) as fitted by the model
p1 = prime %>% mutate(prime_eligible=1)
p0 = prime %>% mutate(prime_eligible=0)
ITT = mean(predict(fit, newdata=p1)) - mean(predict(fit, newdata=p0))  # ITT effect. $520. Similar to above.

# 3. LATE analysis. We can estimate Compliers by looking at those units assigned to 1 and actually received 1.
prime %>% filter(prime_eligible==1) %>% summarize(num_compliers=sum(prime_card), num_total=n())

Pc = 3344/5024 #  estimated proportion of compliers.  67%
LATE = ITT/Pc 
LATE # $894

# Use IV regression. prime_eligible is an instrument
library(AER)
fit_iv = ivreg(pv ~ prime_card + age + income | prime_eligible + age + income, data=prime)
summary(fit_iv)
round(confint(fit_iv), 2) # [806.2, 982.79] is the IV interval

# 2 SLS 
fit1 = lm(prime_card ~ prime_eligible + age + income, prime)
pc_hat = fitted(fit1)
fit2 = lm(pv ~ pc_hat + age + income, prime)
summary(fit2) # same estimate. ($895)

########################################
# EITC Example (DID)
########################################
rm(list=ls())
library(tidyverse)
library(haven)
d = as.data.frame(read_dta("eitc.dta"))
head(d)

eitc = d %>% dplyr::select(year, children, age, ed, work)
head(eitc)
eitc = eitc %>% mutate(post=as.numeric(year >= 1994), 
                       has_kids=as.numeric(children >=1))
head(eitc)

# treated = (has_kids=1)
eitc = eitc %>% group_by(year, has_kids) %>% summarize(work=mean(work),
                                                       children=mean(children),
                                                       age=mean(age),
                                                       ed=mean(ed), 
                                                       post=mean(post))
par(mfrow=c(1,1))
head(eitc)
e1 = eitc %>% filter(has_kids==1)
e0 = eitc %>% filter(has_kids==0) #control group
plot(e1$year, e1$work, col="blue", type="b", pch=20, cex=2, ylim=c(0.3, 0.6), xlab="year", ylab="mean employment")
lines(e0$year, e0$work, col="red", type="b", pch=20, cex=2)
abline(v=1993, lty=3, col="gray")
legend("bottomright", col=c("blue", "red"), 
       lty=c(1, 1), legend=c("treated", "control"))
# Fit DID
fit = lm(work ~ post + has_kids + post*has_kids, eitc)
summary(fit)


########################################
#  Prop 89 Example - Synthetic controls
########################################
rm(list=ls())
library(Synth)

# 2. Load and Inspect the Data
load("smoking2000.RData")
Treated_ID = 3 # 3= CA, 5=CT
Treatment_t0 = 1980

# 3. Prepare the Data for Synthetic Control
prepare_data = function() {
  dataprep(
    foo = smoking,
    #predictors = c("lnincome", "age15to24","retprice", "beer"),
    predictors = c("lnincome", "age15to24","retprice"),
    predictors.op = "mean",
    special.predictors = list(
      list("cigsale", Treatment_t0, "mean"),
      list("cigsale", 1980, "mean"),
      list("cigsale", 1975, "mean")
    ),
    dependent = "cigsale",
    unit.variable = "unit.num",
    time.variable = "year",
    treatment.identifier = Treated_ID,
    controls.identifier = setdiff(c(1:39), Treated_ID),
    time.predictors.prior = seq(1970, Treatment_t0-1),
    time.optimize.ssr = seq(1970, Treatment_t0-1),
    unit.names.variable = c("state"),
    time.plot = c(1970:2000)
  )
}

# 4. Run the Synthetic Control Method
# Change treated.id (13=CA) and t0 for placebo tests.
dataprep.out = prepare_data()
synth.out <- synth(dataprep.out)

# 5. Extract and View Results
synth.tables <- synth.tab(dataprep.res = dataprep.out, synth.res = synth.out)

# Weights of control states
print("Weights of control states:")
print(synth.tables$tab.w)

# Pre-treatment fit comparison
print("Pre-treatment fit comparison:")
print(synth.tables$tab.pred)

# 6. Plot Actual vs Synthetic Cigarette Sales
Treated.Name = smoking %>% filter(unit.num==Treated_ID) %>% pull(state) %>% head(1)

path.plot(
  synth.res = synth.out,
  dataprep.res = dataprep.out,
  Main = paste(Treated.Name, "Cigarette Sales vs Synthetic Control"),
  Ylab = "Per Capita Cigarette Sales",
  Xlab = "Year",
  Legend = c(Treated.Name, "Synthetic Control"),
  Legend.position = "bottomright"
)
abline(v=Treatment_t0, lty=3, lwd=3, col="red")
abline(v=1988, lty=3, lwd=1.5, col="darkgreen")

########################################
# App downloads (see separate .R file)
########################################

