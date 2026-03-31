##########################################################################
##	Class: BUS 41100 Applied Regression Analysis
##	Week 3
##	Panos Toulis
##
##	Data files:
##		-Credit.csv
##    -Insurance
##    -Full Ames house data
######################################################################
rm(list=ls())

options(max.print = 100)
# Example 1: Credit Card data.
par(mfrow=c(1, 1))
credit = read.csv("Credit.csv", stringsAsFactors = T)
cr = credit %>% select(Balance, Rating, Income, Limit)
pairs(cr, pch=20)

# Previously, in Week 2...
reg0 = lm(Balance ~ Income, data=credit)
summary(reg0)  # Income up, debt up...


plot(credit$Income,reg0$residuals, 
     cex=1.2, pch=20, xlab="income", ylab="residuals from SLR")
abline(h=0,lty=3, lwd=2, col="red")

# color the points on the line(users with Balance=0)
plot(credit$Income,reg0$residuals, 
     cex=1.2, pch=20, xlab="income", ylab="residuals from SLR",
     col=1+(credit$Balance==0))
# residual standard error = estimate of σ.
# 398 = n-p = #datapoints - #beta parameters.
plot(Balance ~ Income, credit)
abline(reg0)

# Run first MLR. Add credit rating.
reg1 = lm(Balance ~ Income + Rating, data=credit)
summary(reg1) # Income has negative coefficient!
# What is going on?

# Explain results  by Plotting!
attach(credit)
par(mfrow=c(1, 1))
plot(Rating, Balance, pch=20, cex=0.02 * Income, main="Balance ~ Rating (size=Income)")

plot(credit$Rating,credit$Income)
# Notice why the coefficient changed sign?

# Residuals, CI, prediction
confint(reg1)

Xf = data.frame(Income=c(45, 0), Rating=c(354, 950))
predict(reg1, newdata=Xf, interval = "prediction")


# FWL theorem
# focus on three variables.
credit = read.csv("Credit.csv", stringsAsFactors = T)
credit = credit %>% select(Balance, Income,)
mlr = lm(Balance ~ Income + Rating, credit) # -7.67 is slope of Income in large MLR
coef(mlr)["Income"]

eY = residuals(lm(Balance ~ Rating, credit)) # Regression Y ~ X2 + X3 ... (Exclude X1=Income)
eX = residuals(lm(Income ~ Rating, credit)) # Regression X1 ~ X2  +X3.... 
coef(lm(eY ~ eX))[2]  # -7.8  Same result!! 

# Implicit grouping of data by MLR.
credit = credit %>% mutate(RatingClass = cut(Rating, 10))
credit  = credit %>% group_by(RatingClass) %>% summarize(nx=n(), vx=var(Income), 
                                                          bx=coef(lm(Balance ~ Income))[2])
print(credit) 
  # look into the local regressions. We see all negative results. Most negative slopes in low/mid Rating class.
#  Large neg value in high-rating class but it has only 2 datapoints.
attach(credit)
w = nx*vx  # weights
weighted.mean(bx, w=w) # -7.831 = extremely close to result from lm() model above. 
                       # Discrepancies due to finite samples.

# Topic 1: Categorical variables.
class(credit$Student) # factor (categorical variable)
levels(credit$Student) # different levels of the Student factor
as.numeric(credit$Student) # numerical representation.

# can factors in plot
plot(Balance ~ Income, col=Student, data=credit, pch=20, cex=2)

# or group by operations, etc.
credit %>% group_by(Student) %>% summarize(avg_bal=mean(Balance))

boxplot(Balance ~ Student, main="Balance~Student")

# Now check statistical significance.
par(mfrow=c(1, 1))
reg = lm(Balance ~ Student)
summary(reg)

# expected balance for non-students = 480.37
# another way to get this:
mean(Balance[Student=="No"])  # Average debt for non-students.
mean(Balance[Student=="Yes"]) # Average debt for students.

# student + credit rating
reg = lm(Balance ~ Rating + Student)
summary(reg)

S = as.factor(Student)
plot(Rating, Balance, col=S, pch=20)
legend("topleft", legend = paste("Student: ", levels(S)), fill = c(1, 2))
b = reg$coefficients
abline(b[1] + b[3], b[2], col="red", lwd=3) # student line
abline(b[1], b[2], col="black", lwd=3) # non-student line

# Chat GPT
# Load the necessary libraries
library(ggplot2)

# Load the dataset
credit_data <- read.csv("Credit.csv")

# Run a linear regression of Balance on Rating and Student
lm_model <- lm(Balance ~ Rating + Student, data = credit_data)

# Create a scatterplot of the data and color by Student
ggplot(data = credit_data, aes(x = Rating, y = Balance, color = Student)) +
  geom_point() +
  geom_smooth(data = subset(credit_data, Student == "No"), method = "lm", formula = y ~ x, se = FALSE, color = "blue") +
  geom_smooth(data = subset(credit_data, Student == "Yes"), method = "lm", formula = y ~ x, se = FALSE, color = "red") +
  labs(title = "Scatterplot of Balance vs. Rating by Student",
       x = "Rating",
       y = "Balance") +
  scale_color_manual(values = c("No" = "blue", "Yes" = "red"))


# Topic 2: Interactions
# Student * credit rating (interaction)
reg = lm(Balance ~ Rating * Student)
summary(reg)
plot(Rating, Balance, col=S, pch=20)
legend("topleft", legend = paste("Student:", levels(S)), fill = c(1, 2))
b = reg$coefficients
abline(b[1] + b[3], b[2] + b[4], col="red", lwd=3) # student line
abline(b[1], b[2], col="black", lwd=3) # non-student line

# Create Income Bracket with GPT
#' Prompt: 
#' "I have a variable "Income". Create a new variable "IncomeBracket" with levels 
#'    "low, medium, high" according to whether is below 20% between 20%-80% or higher 80% 
#'     of the entire income distribution."
library(dplyr)
# Load the dataset (if not already loaded)
credit_data <- read.csv("Credit.csv")

# Calculate income percentiles
income_percentiles <- quantile(credit_data$Income, probs = c(0.2, 0.8))

# Create the new variable "IncomeBracket"
credit_data <- credit_data %>%
  mutate(IncomeBracket = cut(Income, 
                             breaks = c(min(credit_data$Income), income_percentiles, max(credit_data$Income)),
                             labels = c("low", "medium", "high"),
                             include.lowest = TRUE))

head(credit_data)

reg = lm(Balance ~ IncomeBracket * Rating, credit_data)
summary(reg)
b = reg$coefficients
attach(credit_data)
plot(Rating, Balance, col=IncomeBracket, pch=20)
legend("topleft", legend=paste("Income: ", levels(IncomeBracket)), 
       fill=c(1, 2, 3))
abline(b[1], b[4], lwd=2, col=1)
abline(b[1] + b[2], b[4] + b[5], lwd=2, col=2)
abline(b[1] + b[3], b[4] + b[6], lwd=2, col=3)

# Test β4=0 (slope of IncomeBracketlow:Rating).
#      We reject because p-value is 0.022 < 0.05.
# This means that the propensity to borrow wrt to credit rating is different 
# in the low income bracket than the high income bracket.
#
# Similarly, we reject β5=0 (slope of IncomeBracketmedium:Rating).
# 
# NOTE: these tests are only for whether β4=0 and β5=0. However, they don't 
# tell us how β4, β5 relate to each other.
# e.g., to test Η0: β4=β5 we would have to know the sampl distribution of b4-b5.
# Alternatively, we can simply get the confidence intervals of β4, β5 and 
# check for overlap. Not entirely precise though, but good enough.

# Topic 4: Polynomial regression
plot(Balance ~ Rating, pch=20, xlim=c(0, max(Rating)))
reg1 = lm(Balance ~ Rating)
abline(reg1, col="red", lwd=2) # LS line
R2 = Rating^2 # second power.
# reg2 = lm(Balance ~ RatingR2)
reg2 = lm(Balance ~ Rating + R2)
summary(reg2)
# To plot the blue line for poly model we need a trick.
b = reg2$coefficients
ord = order(Rating)
# xvals = seq(0, 1000, length.out=1e4)  # possible values for Rating.
# yfitted = b[1] + b[2] * xvals + b[3] * xvals^2
# yrat = b[1] + b[2] * xrat^2
lines(Rating[ord], reg2$fitted.values[ord], lwd=3, col="blue")
legend("topleft", legend=c("linear", "quadratic"), fill=c("red", "blue"))

attach(cr)
# 10. Over-fitting
# Get subset of 15 points
i = c(185, 386, 300,   4, 121, 249,  13,  77 ,226,  65,   7, 384, 336, 317,  53)
B = Balance[i]
R = Rating[i]
plot(B ~ R, xlab="Rating", ylab="Balance", pch=20, 
     xlim=c(0, max(Rating)), ylim=c(-1000, 4000))
reg1 = lm(B ~ R)
abline(reg1, col="red", lwd=2) # LS line
np = 20  # number of powers to consider
X = matrix(0, nrow=15, ncol=np)  # fill in X matrix.
for(i in 1:np) {
  X[, i] = R^i  # i-th column is Rating in i-th power.
}
regN = lm(B ~ X + 0) # B ~ R + R^2 + R^3....
summary(regN)
b = regN$coefficients
rating_vals = seq(0, 1000, length.out=1000)
y = sapply(rating_vals, function(z) {
  x = z^seq(1:np)
  sum(x * b, na.rm=T)
})
ord = order(R)
# lines(R[ord], regN$fitted.values[ord], lwd=3, col="blue")
lines(rating_vals, y, lwd=2,  col="blue")
legend("topleft", legend=c("linear", "20-deg poly"), fill=c("red", "blue"))

# Example: Insurance data
rm(list=ls())
par(mfrow=c(1, 1))
ins = read.csv("Insurance.csv")
reg = lm(charges ~ age, data=ins)
summary(reg)
plot(charges ~ age, data=ins, pch=20, xlab="age", ylab="charges")
abline(reg, col="red", lwd=2)

reg = lm(charges ~ age * smoker, data=ins)
summary(reg)

HighBMI = with(ins, (bmi > median(bmi)))
S = with(ins, as.factor(1+(smoker=="yes") +  2*(bmi > median(bmi))))

# S = 1  -- non-smoker, non-HighBMI
# S = 2 -- smoker, non-HighBMI
# S = 3  -- non-smoker, HighMBI
# S = 4 -- smoker, HighBMI
plot(charges ~ age, data=ins, col=S, 
     pch=20, xlab="age", ylab="charges", main="red = smoker")
legend("topleft", legend = paste("smoker/bmi: ", levels(S)), fill = levels(S))


# Use different 
reg = lm(charges ~ age*smoker + age*HighBMI, data=ins)
summary(reg)
# Why are interaction terms non-significant?


## Last Example: Ames house
# Description https://www.kaggle.com/c/house-prices-advanced-regression-techniques/data  
rm(list=ls())
library(dplyr)
house = read.csv("AmesHousing.csv", stringsAsFactors = T)
head(house) # a lot of variables!
nrow(house) #  2930 houses.
ncol(house)  # 82 variables. A lot of information!
dim(house) # data dimension. Same info

summary(house) # mostly categorical

names(house)
# [1] "Order"           "PID"             "MS.SubClass"     "MS.Zoning"       "Lot.Frontage"    "Lot.Area"       
# [7] "Street"          "Alley"           "Lot.Shape"       "Land.Contour"    "Utilities"       "Lot.Config"     
# [13] "Land.Slope"      "Neighborhood"    "Condition.1"     "Condition.2"     "Bldg.Type"       "House.Style"    
# [19] "Overall.Qual"    "Overall.Cond"    "Year.Built"      "Year.Remod.Add"  "Roof.Style"      "Roof.Matl"      
# [25] "Exterior.1st"    "Exterior.2nd"    "Mas.Vnr.Type"    "Mas.Vnr.Area"    "Exter.Qual"      "Exter.Cond"     
# [31] "Foundation"      "Bsmt.Qual"       "Bsmt.Cond"       "Bsmt.Exposure"   "BsmtFin.Type.1"  "BsmtFin.SF.1"   
# [37] "BsmtFin.Type.2"  "BsmtFin.SF.2"    "Bsmt.Unf.SF"     "Total.Bsmt.SF"   "Heating"         "Heating.QC"     
# [43] "Central.Air"     "Electrical"      "X1st.Flr.SF"     "X2nd.Flr.SF"     "Low.Qual.Fin.SF" "Gr.Liv.Area"    
# [49] "Bsmt.Full.Bath"  "Bsmt.Half.Bath"  "Full.Bath"       "Half.Bath"       "Bedroom.AbvGr"   "Kitchen.AbvGr"  
# [55] "Kitchen.Qual"    "TotRms.AbvGrd"   "Functional"      "Fireplaces"      "Fireplace.Qu"    "Garage.Type"    
# [61] "Garage.Yr.Blt"   "Garage.Finish"   "Garage.Cars"     "Garage.Area"     "Garage.Qual"     "Garage.Cond"    
# [67] "Paved.Drive"     "Wood.Deck.SF"    "Open.Porch.SF"   "Enclosed.Porch"  "X3Ssn.Porch"     "Screen.Porch"   
# [73] "Pool.Area"       "Pool.QC"         "Fence"           "Misc.Feature"    "Misc.Val"        "Mo.Sold"        
# [79] "Yr.Sold"         "Sale.Type"       "Sale.Condition"  "SalePrice"  

View(house)
# Start simple.
reg1 = lm(SalePrice ~ Garage.Cars, house)
summary(reg1) # Having more garage space is great. But is it that great?

boxplot(Gr.Liv.Area ~ Garage.Cars, house) # more garage space, more space overall (of course.)

# Weeks 1-2: price-size
plot(SalePrice ~ Gr.Liv.Area, house, pch=20, cex.lab=2, cex.main=2, xlab="sq ft", main="price ~ size")

# What are those cheap but large houses?
a=house %>% filter(Gr.Liv.Area > 4000, SalePrice < 250000)
b=house %>% filter(Gr.Liv.Area > 4000, SalePrice > 500000)
cbind(as.vector(a[1,]), as.vector(b[1,])) # put an expensive (b) and inexpensive (a) house side-by-side

# is it the neighborhood?
house %>% group_by(Neighborhood) %>% summarize(m=median(SalePrice)) %>% arrange(desc(m)) %>% print(n=100)

# why is this a better neighborhood?
house %>% group_by(Neighborhood) %>% 
          summarize(median_price=median(SalePrice), num=n(), 
                    median_age=median(Year.Built),
                    nearby_good_pct=round(100*mean(Condition.1 %in% c("PosA", "PosN")), 2), 
                    nearby_badPct=round(100*mean(Condition.1 %in% c("Artery", "Feedr")), 2)) %>% 
          arrange(desc(median_price)) %>% print(n=100)

#Check how other variables can help
house %>% group_by(Sale.Condition) %>% summarize(m=median(SalePrice)) %>% arrange(desc(m))
house %>% group_by(Condition.1) %>% summarize(m=median(SalePrice)) %>% arrange(desc(m))
house %>% group_by(Neighborhood, Condition.1) %>% summarize(num=n(), m=median(SalePrice)) %>% arrange(desc(m)) %>% print(n=100)
# See Edwards,Artery vs Edwards, PosN

# SLR as in Week 1-2
reg0 = lm(SalePrice ~ Gr.Liv.Area, house)
# Are we fitting well? Compare y^ with y
yhat0 = reg0$fitted.values
par(mar=rep(8,4))
plot(yhat0, reg0$residuals, pch=20, cex.lab=2.5, cex.main=2.5,cex=0.8, ylab="residuals", xlab="Y^ from SLR", 
          main="SLR residual plot", col="blue") 
abline(h=0, lty=3, lwd=3, col="gray") # horizontal line at 0

# Can we improve with MLR?
# MLR Throw everything in
lm(SalePrice ~ ., data=house) # error! lm() cannot work with NA values.
complete.cases(house) # shows how many datapoints have all information.
sum(complete.cases(house))
house = house %>% na.omit # empty!! Missing information (NA) in each row. We need to remove some columns
nrow(house) 

# try again
house = read.csv("AmesHousing.csv", stringsAsFactors = T)
summary(house) # See Alley, Pool, Fence, Misc,Feature are worst offenders.
# remove worst offenders
house = house %>% select(-c(Order, PID, Lot.Frontage, Alley, Fireplaces, Fireplace.Qu, Pool.QC, Fence, Misc.Feature ))
sum(complete.cases(house)) # 2683 datapoints with full info. 
house = house %>% na.omit

reg = lm(SalePrice ~ ., data=house) # try regression again. Works!

summary(reg) # not all rows shown

options(max.print=5000)
summary(reg) # not all rows shown

# evaluate  with residual plot
yhat = reg$fitted.values
plot(yhat, reg$residuals, pch=20, cex.lab=2.5, cex.main=2.5,cex=0.8, ylab="residuals", xlab="Y^ from MLR", 
     main="MLR residual plot", col="blue")
abline(h=0, lty=3, lwd=3, col="gray") # horizontal line at 0

# Looks better. We will use more tools in Weeks 4 and 5 (model diagnostics & selection).
# Which one are we still getting so wrong?
which.min(as.numeric(reg$residuals))
house[2004,] # Very large house but not popular neighborhood. Also Lot may be strange (irregular shape, tilted)

house %>% filter(Gr.Liv.Area > 3000) %>% group_by(Neighborhood) %>% summarize(num=n())
# Examples of very large houses are in not popular areas. That explains why we make large prediction errors.

# IMDB
rm(list=ls())
library(dplyr)
imdb = read.csv("imdb_large.csv", stringsAsFactors = T) # full dataset.

head(imdb)
nrow(imdb) # 3779 movies
ncol(imdb) # 28 features / movie
colnames(imdb)
# View(imdb)


length(unique(imdb$actor_1_name)) # 2098 unique values for Actor 1.

imdb2 = imdb %>% mutate(actor=cut( log(1+actor_1_facebook_likes), breaks=3, labels = c("low", "med","high") ), 
                        director=cut( log(1+director_facebook_likes), breaks=3, labels = c("low", "med","high") ))

imdb2 = imdb2 %>% select(gross, budget, actor, director)
head(imdb2) # smaller dataset

plot(gross ~ budget, imdb2)
# transform to log-log
imdb2 = imdb2 %>% mutate(gross = log(gross), budget=log(budget)) 
plot(gross ~ budget, imdb2)

# fit with all interactions.
fit = lm(gross ~ .^2, data=imdb2)
summary(fit)
boxplot(gross ~ actor, imdb2)

