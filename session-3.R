#' 41100 Applied Regression Class
#' Panos Toulis, panos.toulis@chicagobooth.edu
#' R Review Session 3
#' 
#' 
rm(list=ls())
#' Task list
#' 1. Interactions
#' 2. Factors.
#' 3. Counterfactual exercises.

# 1. interactions
attach(iris) # add columns of iris to environment
# interaction of Petal length and Species.
reg = lm(Sepal.Length ~ Petal.Length * Species)
summary(reg)

# What Species is baseline? setosa --- the one that doesn't show up in the results
#' Interpretation?
#'  Speciesversicolor = delta in average Sepal Length between "versicolor" and "setosa" (baseline)
#'  Speciesvirginica  = delta in average Sepal Length between "virginica" and "setosa" (baseline)
#' - Do we see significant differences in average length? (yes, from p-values)
#' 
#' Petal.Length:Speciesversicolor = delta in slope (Sepal Length ~ Petal Length) between "versicolor" and "setosa" (baseline)
#' Petal.Length:Speciesvirginica = delta in slope (Sepal Length ~ Petal Length) between "virginica" and "setosa" (baseline)
#' - Significant differences in the slopes? No. 
#'   slope: IF sepal length / petal length  is small then the flower looks more 'flowery'.

plot(Sepal.Length ~ Petal.Length, pch=20, col=Species, ylim=c(0, 8), xlim=c(0, 8))
# interaction lines
abline(4.2132, 0.5423)  # setosa
abline(4.2132-1.8056, 0.5423+0.2860, col="red") # versicolor
#   How to get these numbers? 
#     intercept: versi - setosa = versi - 4.2132 = - 1.8056
#     slope: similar
abline(4.2132-3.1535, 0.5423+0.4534, col="green") # virgininca
# We see that slopes are not significantly different, but the intercepts are. 
#   Why? Perhaps too few data points. 
#        Baseline is also too centered ---> imprecise estimate
# The conclusion is that the sizes differ but the flower shapes (analogies) do not.

# 2. factors
Species  # that's a factor. Baseline=setosa.
# working with factors.
table(Species) # tabulate the values
Species[1] # 
class(Species)  # factor
as.character(Species) # as character name
levels(Species)  # categories as strings
as.numeric(Species) # as numeric = index of Species[1] in levels

Species[1] == Species[2] # we can test equality as usual
Species[1] + 10 # cannot do that

# Let's change the baseline
Species2 = relevel(Species, ref = "versicolor")
Species
Species2
all(Species2==Species) # Same data.

reg2 = lm(Sepal.Length ~ Petal.Length * Species2)
summary(reg2) # In the regression, versicolor is the baseline.

## Load credit data
rm(list=ls())
credit = read.csv("Credit.csv")
attach(credit)

# Example in Class.
q = quantile(Income, probs = c(.2, 0.8))  # 20% and 80% quantiles of income
ind = 1 + (Income >= q[1]) + (Income >= q[2]) # index of income bracket
 #  1 = income < 19.2
 #   2 = income > 19.2 and income < 63
 # 3 = income > 63

v = c("low", "medium", "high")[ind] # multiple selections at one time

IncomeBracket = factor(v) # reference is "high" now. "unexpected"
reg = lm(Balance ~ IncomeBracket * Rating)
summary(reg)

# We can test delta-slopes between medium-high and low-high.
# How to test that slopes medium = low?
# Change order of factor levels (categories)
IncomeBracket = relevel(IncomeBracket, ref="low")

reg2 = lm(Balance ~ IncomeBracket * Rating)
summary(reg2)  # Test that slopes low=medium?

#' Implied models:
#'  Low income bracket: Balance = -548 + 3.6 * Rating
#'  Med income bracket: Balance = -644 + 3.6 * Rating (delta slope not significant.)
#'  High income bracket:Balance = -769 + 2.94 * Rating (delta slope is significant)
#'        (high - low = high - 3.59 = -0.65 --> high = 3.59 - 0.65 = 2.94)

# No statistical difference in Balance/Rating slopes between Low and Medium income groups.
# There is statistically significant difference in slopes between Low and High.
# (same result as before).

#' 3. Counterfactual exercise (HW-3)
#'
#' (Explore hypothesis public policy intervention to BMI.
#'  The current HW explores another counterfactual with reduced smoking.)
#' 
rm(list=ls())
ins = read.csv("Insurance.csv")
attach(ins)

reg = lm(charges ~ .^2, ins)  # all interactions. HW 3
#' what does the syntax mean?
#'    . = “use all other variables in ins as predictors (except the response)”
#'    ^2 = “include all terms up to degree 2” 
#'          (main effects and all two-way interactions), 
#'          but no three-way (or higher) interactions.
summary(reg)

# Code to create hypothetical population where BMI is p% lower.
bootstrap_US_population = function(p) {
  I = sample(1:nrow(ins), replace=T)
  ins_boot = ins[I,]   # "bootstrap" insurance dataset
  ins_boot$bmi = (1-p/100)* ins_boot$bmi  # reduce bmi by p%
  pred = predict(reg, ins_boot) # make prediction of charges.
  mean(pred) # predicted average expense/patient
}

# Run 2000 simulated scenarios where we reduce BMI by p%
y = replicate(5000, {
  bootstrap_US_population(1) # can play around with this number to see how savings change.
})
hist(y) # histogram of simulated expense/patient.
baseline_expense = mean(predict(reg, ins)) # baseline expense/patient
abline(v=baseline_expense, col="red", lwd=3)

savings = baseline_expense - mean(y) # average savings/patient
50*savings # Total savings = savings/patient x 50million patients.
          # 1% decrease BMI = ~5 billion dollars in healthcare savings.



#' 4. 3-way interaction (HW3 - Q4)
ins$BmiHigh = ins$bmi > median(ins$bmi)
# ins$BmiHigh = as.factor(ins$BmiHigh) # not necessary if using `lm`

reg = lm(charges ~ age * smoker * BmiHigh, data=ins)
summary(reg)

# (Intercept)               -1954.804    605.734  -3.227  0.00128 ** 
# age                         262.049     15.051  17.411  < 2e-16 ***
# smokeryes                 15644.530   1351.784  11.573  < 2e-16 ***
# BmiHighTRUE                -234.487    872.045  -0.269  0.78805    
# age:smokeryes               -31.697     33.914  -0.935  0.35014    
# age:BmiHighTRUE               9.083     20.875   0.435  0.66353    
# smokeryes:BmiHighTRUE     17543.889   1910.678   9.182  < 2e-16 ***
# age:smokeryes:BmiHighTRUE    33.049     46.544   0.710  0.47779   

#' How many sub-groups? 
#'    2 for smoker (no/yes) and 2 for BmiHigh (False/True) --> 4 sub groups
#' Population size? 
#'    `table` function! table(ins$smoker, ins$BmiHigh)
#' What is the implied regression model?
#'    Create 4 indicators 
#'    E[charges | age, smoker, BmiHigh] = 
#'      -1954.804 
#'      + 262.049 * age 
#'      + 15644.530 * 1{smoker = "yes"} 
#'      - 234.487 * 1{BmiHigh = TRUE} 
#'      - 31.697 * age * 1{smoker = "yes"}
#'      + 9.083 * age * 1{BmiHigh = TRUE} 
#'      + 17543.889 * 1{smoker = "yes"} * 1{BmiHigh = TRUE}
#'      + 33.049 * age * 1{smoker = "yes"} * 1{BmiHigh = TRUE}

