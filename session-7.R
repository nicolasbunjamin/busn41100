#' 41100 Applied Regression Class
#' Panos Toulis, panos.toulis@chicagobooth.edu
#' R Review Session 7
#' 

#' Task list

#' 1. Logistic regression/Interpretation (Customer churn data.)
#' 2. Classification trees. Model selection.

# 1. Customer churn data.
rm(list=ls())
library(tidyverse)
load_data = function() {
  telco = read.csv("Telco-Customer-Churn.csv", stringsAsFactors = T)
  telco$customerID = NULL # not useful
  telco$PaymentMethod = NULL
  # Run: subset(telco, DeviceProtection=="No internet service") -> observe multicollinearity
  telco = telco %>% filter(InternetService != "No" & PhoneService != "No") # focus on cases where there are services.
  telco$PhoneService = NULL
  telco$TotalCharges = NULL
  telco = droplevels(telco)
  return(telco)
}

# EDA
telco = load_data()
summary(telco)
table_churn = function(x) {
  M = table(x, telco$Churn)
  cbind(M, churn_rate=100*round(M[,2] / (M[,1] + M[,2]), 3))
}

table_rates = function(x,y) {
  M = table(x, y)
  S = rowSums(M) # row sums (sum over y)
  k= ncol(M)
  for(j in 1:k) {
    M = cbind(M, 100*round(M[,j] / S, 3))
  }
  return(M)
}

# EDA. Nice thing about categorical data is that we can tabulate
table_churn(telco$gender) # same churn
table_churn(telco$SeniorCitizen) # senior customers less loyal (higher churn rate)
table_churn(telco$Partner)  # higher churn for those without partner.
table_churn(telco$PaperlessBilling)  # higher churn for those with paperless billing.
 
# Might have to do with seniority?
# table_rates(telco$SeniorCitizen, telco$PaperlessBilling) # surprising??
table_churn(telco$InternetService) # Fiber optic has much higher churn!
table_churn(telco$OnlineSecurity) # OnlineSecurity=YES means lower churn.
table_churn(telco$OnlineBackup)
# table(telco$OnlineBackup, telco$InternetService)
table_churn(telco$DeviceProtection)
table_churn(telco$TechSupport)
table_churn(telco$MultipleLines) # Having multiple lines or not does not matter.
#' All these services have very similar churn rates. Probably bought together.
#' It seems that from those customers who do have internet service, 
#' those who *don't* have special services (e.g., online backup) churn more frequently.
#' 
#' Hypothesis: These services are valuable. Or have good customer support.

table_churn(telco$StreamingTV) # similar churn rates.
table_churn(telco$StreamingMovies) # similar churn rates.
# Similar to above but our churn is overall worse for these services.
# Could be related to fiber?
table_rates(telco$InternetService, telco$OnlineSecurity)
table_rates(telco$InternetService, telco$StreamingMovies)

# It seems that add-ons (OnlineSecurity) are mostly on DSL.
# Streaming TV/Movies are mostly on Fiber. 

# Contract?
table_churn(telco$Contract) # much higher churn at month-to-month

table_rates(telco$Contract, telco$OnlineSecurity)
# Something interesting here. Contract determines add-ons.
#   Longer-term contracts likelier to have add-ons
table_rates(telco$Contract, telco$InternetService)
#  ...but longer-term unlikelier to have Fiber or internet service at all!
# Is it possible to disentangle the effects of Fiber and Contract Type?

boxplot(MonthlyCharges ~ Churn, data=telco)
# boxplot(TotalCharges ~ Churn, data=telco)
boxplot(MonthlyCharges ~ Contract, data=telco)
# potentially price is significant.

# It seems that the following are important factors.
#' Senior, Partner
#'   (more serior, with partner, churn less)
#' InternetService 
#'     (Fiber has more churn than DSL)
#' OnlineSecurity, OnlineBackup, DeviceProtection, TechSupport
#'  (these add-ons work well.)
#' Contract
#'    (month-to-month churn much more.)

# Any working hypotheses? Which customers are we losing? What could we do?

## Run GLM to dive deeper.
telco = load_data()
fit0 = glm(Churn ~ Contract, data=telco, family="binomial")
summary(fit0)
exp(coef(fit0))
#' Interpretation: 
#' P(churn| one-year)/P(no churn|one-year)  = 0.19  x  P(churn| monthly)/P(no churn| monthly)
#'   briefly, odds(churn | one-year) = 0.19  x odds(churn | month-to-month)
#' odds of churn reduces 81% when moving from monthly (baseline) to one-year contract (all else fixed...)
#' odds of churn reduces 95% when moving from monthly (baseline) to two-year contract.
#' Can also take ratios: 0.052 / 0.19 =~ 0.27
#'   odds of churn reduces 63% when moving from one-year (new baseline) to two-year contract.

fit2 = glm(Churn ~ InternetService*Contract, data=telco, family="binomial")
summary(fit2)
# No interactions.

fit3 = glm(Churn ~ InternetService + Contract, data=telco, family="binomial")
summary(fit3)
AIC(fit2); AIC(fit3)

fit5 = glm(Churn ~ ., data=telco, family="binomial")
summary(fit5)

fit6 = glm(Churn ~ .^2, data=telco, family="binomial")
summary(fit6)  # Because we don't see strong effects, implies likely multicolinearity

full = fit6
empty = glm(Churn ~1, data=telco, family="binomial")

out = step(empty, scope=list(lower=empty, upper=full), direction="forward")
summary(out)

#' Some Important vars. Remember to compare to 0.05/length(coef) ~ = 0.001  (and not 0.05)
#' 
#' ContractOne year                              -1.632137   0.354599  -4.603 4.17e-06 ***
#' InternetServiceFiber optic                     0.678768   0.131254   5.171 2.32e-07 ***
#' tenure                                        -0.050584   0.004103 -12.330  < 2e-16 ***
#' OnlineSecurityYes                             -0.487132   0.127622  -3.817 0.000135 ***
#' PaperlessBillingYes                            0.460018   0.098529   4.669 3.03e-06 ***
#' ContractOne year:tenure                        0.022759   0.006886   3.305 0.000949 ***
#' ContractOne year:StreamingMoviesYes            1.018797   0.287369   3.545 0.000392 ***
#' ContractOne year:InternetServiceFiber optic   -1.222721   0.295488  -4.138 3.50e-05 ***


#' Additional interactions
#' ContractOne year:TechSupportYes                0.603417   0.220324   2.739 0.006167 ** 
#' InternetServiceFiber optic:StreamingMoviesYes  0.627093   0.222034   2.824 0.004738 ** 

# Some observations:
#'  - Strong tenure effects. The longer someone stays with us, the less likely it is to leave.
#'  - Fiber optic is a problem. Picture is complicated. Fiber optic + long-term users means strong retention.
#'     However, there may be a problem with Fiber optic and streaming of movies that makes some people unhappy.
#'     This is evident by looking at the additional interaction terms. We see that even long-term users who stream movies may leave.
#'     This will require some further investigation into user feedback/complaints.
#'  - OnlineSecurity (and other Services) tend to work well. But these are mostly on DSL not Fiber. 
#'  

# Let's remove tenure/Contract type, which may be obscuring these results.
telco$Contract = NULL
telco$tenure = NULL
full = glm(Churn ~ .^2, data=telco, family="binomial")
empty = glm(Churn ~1, data=telco, family="binomial")

out = step(empty, scope=list(lower=empty, upper=full), direction="forward")
summary(out)

# OnlineSecurityYes                              -0.83135    0.08257 -10.068  < 2e-16 ***
# TechSupportYes                                 -0.52433    0.15410  -3.403 0.000668 ***
# InternetServiceFiber optic                      0.61080    0.15509   3.938 8.20e-05 ***
# OnlineBackupYes                                -0.82042    0.15794  -5.194 2.05e-07 ***
# PartnerYes                                     -0.70298    0.15091  -4.658 3.19e-06 ***
# DeviceProtectionYes                            -0.43160    0.07335  -5.884 4.00e-09 ***

# In the absence of any tenure data, we see that the model shows mostly additive effects, and no interactions, on user experience.
# i.e., online services are good, while there is a problem with fiber optic (as found above.)
# We definitely need to focus on Fiber optic services.

# The following question is also important: Since month-to-month users mostly use Fiber optic, is there something we could do better?
#  e.g., Are these users just disappointed by our service, or are they constantly shopping around?

t1 = telco %>% filter(Contract=="One year")
summary(glm(Churn ~  InternetService, t1, family="binomial"))
# This shows that even for customers with 1-year contract there is a problem with Fiber.
t1 %>% group_by(InternetService) %>% summarize(rate=mean(Churn=="Yes")) # 2x higher churn rate


# 2. (BONUS) Classification tree
telco = load_data()
telco$Contract = NULL
telco$tenure = NULL

library(rpart)  # library for regression/classification trees.
library(rpart.plot)  # plot
tr = rpart(Churn ~., data=telco, method="class", control=list(cp=0.006))

rpart.plot(tr)
rpart.plot(tr, type=4, cex=0.8, faclen = 12)

round(tr$variable.importance, 2)
# Leaf/terminal nodes (circles) are the fitted Y ( Churn) values.
# For binary variable, convention is that "yes" is left, "no" is right.
# e.g., Predict Churn=YES only when 
#   No OnlineSecurity, No TechSupport, Fiber Optic, and no OnlineBackup

# Same convention (left="yes", right="no")
yhat = predict(tr, newdata = telco, type="class")
M = table(telco$Churn, yhat)
round(diag(M) / rowSums(M), 3)
