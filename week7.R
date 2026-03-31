###   BUS 41100, Applied Regression
##   Panos Toulis, panos.toulis@chicabooth.edu
##   Week 7. Generalized Linear Models
rm(list=ls())

# 1. Model binary Y with MLR? What could go wrong?
ad = read.csv("Advertising01.csv")
fit = lm(salesHigh ~ ., data=ad)
par(mfrow=c(2, 2))
plot(fit, pch=20, col="blue")


# 2. Logistic function
par(mfrow=c(1, 1))
u = seq(-5, 5, length.out=1000)
plot(u, exp(u) / (1 + exp(u)), type="l", lwd=5, col="blue")
abline(h=0.5, lty=3)

# 3. Logistic regression.
fit = glm(salesHigh ~ ., family="binomial", data=ad)
summary(fit)

# 4. Challenger data
chal = read.csv("challenger.csv")
head(chal)
fit = glm(distress_ct  ~ temperature + pressure, data=chal, family="binomial")
summary(fit)



par(mfrow=c(1, 2))
plot(pressure ~ temperature, data=chal, pch=20, cex=3, col=distress_ct + 1)
legend("bottomright", c("ok", "fail"), col=c(1, 2), cex = 1.3, pch=c(20, 20))
plot(pressure ~ temperature, data=chal, pch=20, cex=3, col=rgb(1, 0, 0, fit$fitted.values), main="fitted model")

# 4b. Prediction
Xf = data.frame(temperature=31, pressure=200)
predict(fit, newdata=Xf, type="response")
summary(fit)
 
## Model selection
reg0 = glm(distress_ct ~ 1, data=chal, family="binomial")
reg1 = glm(distress_ct ~ temperature + pressure, data=chal, family="binomial")
anova(reg0, reg1, test = "Chisq")

# Bootstrap version of this test.
Tobs = AIC(reg1)

# Generate data under null that temperature and pressure are independent of Y.
Tvals = replicate(5000, {
  chal_boot = chal %>% mutate(distress_ct = sample(distress_ct))
  reg = glm(distress_ct ~ temperature + pressure, data=chal_boot, family="binomial")
  AIC(reg)  
})
par(mar=rep(5, 4))
par(mfrow=c(1, 1))
hist(Tvals, breaks=50)
abline(v=Tobs, col="red")
p = mean(Tvals >= Tobs)
2*min(p, 1-p) # pval = 0.0076
# ChatGPT
# Load required libraries
# Load required libraries
library(ggplot2)
library(readr)

# Load the dataset
challenger_data <- read_csv("challenger.csv")

# Fit a logistic regression model
model <- glm(distress_ct ~ temperature + pressure, data = challenger_data, family = binomial)

# Calculate fitted probabilities
fitted_probs <- predict(model, type = "response")

# Create a scatterplot with larger points and axis labels
ggplot(challenger_data, aes(x = temperature, y = pressure, alpha = fitted_probs)) +
  geom_point(color = "red", size = 4) +  # Increase the size of points
  scale_alpha_continuous(range = c(0.1, 1)) +
  labs(x = "Temperature", y = "Pressure", alpha = "Fitted Probabilities") +
  theme_minimal() +
  theme(axis.text = element_text(size = 14),  # Adjust the size of axis labels
        axis.title = element_text(size = 16),  # Adjust the size of axis titles
        legend.position = "none")  # Remove the legend




## Example 2. Customer churn.
telco = read.csv("Telco-Customer-Churn.csv", stringsAsFactors = T)
head(telco)

library(dplyr)
# Let's focus our analysis. ID is not useful.
telco = telco %>% dplyr::select(-c(customerID))

fit = glm(Churn ~ . - TotalCharges, data=telco, family="binomial")
summary(fit)

#' exp(-0.6) = 46% smaller (about half) churn odds of churning under 1-year contract vs m-m.
M = table(telco$Churn, telco$Contract)
M[2,]/colSums(M)
#' exp(-0.03) = every month of tenure decreases churn odds by 3%.
#' Concerning that Fiber, MultipleLines is associated with higher churn.

rm(list=ls())
library(randomForest)
library(ggplot2)

# Assuming 'data_frame' is your preprocessed data frame with one-hot encoded categorical variables
# and 'Churn_numeric' is the target variable.
library(dplyr)
telco = read.csv("Telco-Customer-Churn.csv", stringsAsFactors = T)
telco = telco %>% dplyr::select(-customerID) %>% na.omit
# Fit the Random Forest model
rf_model <- randomForest(Churn ~ ., data=telco, ntree=100, importance=TRUE)

# Extract feature importance
importance <- importance(rf_model)
feature_names <- row.names(importance)

# Create a data frame for plotting
feature_importance_df <- data.frame(Feature = feature_names, Importance = importance[, "MeanDecreaseAccuracy"])

# Ordering the results by importance
feature_importance_df <- feature_importance_df[order(-feature_importance_df$Importance), ]

# Taking the top 20 features
top_feature_importance_df <- head(feature_importance_df, 20)

# Plotting the feature importances using ggplot2
ggplot(top_feature_importance_df, aes(x=reorder(Feature, Importance), y=Importance)) +
  geom_bar(stat="identity") +
  coord_flip() +  # Flip the axes
  theme_light() +
  xlab("Features") +
  ylab("Increase in MSE due to variable") +
  ggtitle("Top 20 Feature Importances in Predicting Customer Churn")


# 5. Spotify data
music = read.csv("spotify.csv")
View(music) 
# Nice description http://web.stanford.edu/~jangjj/spotify-audio-features/index.html
# Can you find the most danceable song?
out = apply(music, 1, function(row) {
  r = as.numeric(row[1:13])
  r[2] + r[4]
})
 # maximize danceability +  energy
music[which.max(out), ]

music$song_title = NULL
music$artist = NULL
N = nrow(music)

# Split data
rm(list=ls())
music = read.csv("spotify.csv")
music$song_title = NULL  # remove the columns
music$artist = NULL      # ..we don’t care about.
N = nrow(music)          # no. of data points
music = music[sample(1:N), ]
sel = sample(1:N, size= as.integer(0.75 * N), replace=F)

train = music[sel, ]    # train data
test = music[-sel, ]    # test data

# Fit full model
full = glm(like ~ ., data=train, family = "binomial")
summary(full)

# Stepwise model
null = glm(like ~ 1, data=train, family = "binomial")
sc = list(lower=null, upper=full)
smart = step(null, scope=sc, direction="forward")
summary(smart)

# Prediction with cutoff = 0.5
full_pred = predict(full, newdata = test, type="response") 
smart_pred = predict(smart, newdata = test, type="response")

# cutoff=0.5
full_class = as.numeric(full_pred > 0.4)
smart_class =as.numeric(smart_pred > 0.5)

M0 = table(test$like, full_class) # confusion matrix for full

M0
diag(M0) / rowSums(M0) # (specificity, sensitivity) 

M1 = table(test$like, smart_class)# confusion matrix for smart
diag(M1) / rowSums(M1)

# Uniformity test.
random_class = rbinom(505, size=1, prob=0.5)
Mrand = table(test$like, random_class)
Mrand
diag(Mrand) / rowSums(Mrand)


# ROC surves
full_roc = matrix(0, nrow=0, ncol=2)
smart_roc = matrix(0, nrow=0, ncol=2)
all_cuts = seq(0, 1, length.out=1000)

for(cutoff in all_cuts) {
  # 1. Classify with cutiff
  full_class = as.numeric(full_pred > cutoff)
  # 2. Create confusion matrix
  M1 = table(test$like, full_class)
  # 3. Store result only when there some zeros and some ones in prediction.
  if(length(diag(M1)) == 2) {
    full_roc = rbind(full_roc, diag(M1) / rowSums(M1))
  }
  smart_class = as.numeric(smart_pred > cutoff)
  M0 = table(test$like, smart_class)
  if(length(diag(M0)) == 2) {
    smart_roc = rbind(smart_roc, diag(M0) / rowSums(M0))
  }
}

par(mfrow=c(1, 1))

plot(1-full_roc[,1], full_roc[, 2], type="l", lwd=2, 
     col="blue", main="ROC curves", xlab="1-specificity", 
     ylab="sensitivity")
lines(1-smart_roc[, 1], smart_roc[, 2], col="red", lwd=2)
lines(all_cuts, all_cuts)
legend("bottomright", legend=c("full", "smart"), col=c("blue", "red"), 
                               lty=c(1, 1), lwd=c(3, 3))

# AUC calculation
require(pracma)
abs(trapz(1-full_roc[, 1], full_roc[, 2]))
abs(trapz(1-smart_roc[, 1], smart_roc[, 2]))

# 
# # Multinomial regression on IMDB data.
# rm(list=ls())
# library(nnet)
# library(dplyr)
# imdb = read.csv("imdb_large.csv", stringsAsFactors = T)
# head(imdb)
# imdb = imdb %>% dplyr::mutate(director_likes = log(director_facebook_likes+1),
#                               actor_likes = log(actor_1_facebook_likes+1),
#                               log_budget = log(budget), 
#                               quality = cut(imdb_score, breaks=4, labels=c("low", "medium", "high", "very_high") ) ) %>% 
#   dplyr::select(director_likes, actor_likes, log_budget, quality) %>% na.omit
# 
# 
# fit = multinom(quality ~., data=imdb)
# 
# #Uncertainty very similar to logit
# exp(coef(fit)) #these numbers are all below 1 -> odds go down as cyl, displ, go up. But manuals have *worse* MPG? Why? Answer: holding all else fixed!
# exp(confint(fit))
# 
# mlogit.probs = fit$fitted.values
# head(mlogit.probs)
# preds = predict(fit, newdata = imdb, type="class")
# table(imdb$quality, preds)

# hwy.factor, data=mpg, xlab="Highway MPG", ylab="Engine displacement (liters)", cex.lab=1.25)

mpg = read.csv("fueleconomy.csv")
mpg$hwy.factor = factor(mpg$hwy.factor, labels=c("low", "medium", "high", "ultra"), ordered=TRUE)


# pdf("fuel_boxplots.pdf", width=10, height=4)
par(mfrow=c(1,2), mar=c(5, 4, 1, 2))
boxplot(displ ~ hwy.factor, data=mpg, xlab="Highway MPG", ylab="Engine displacement (liters)", cex.lab=1.25)
boxplot(cyl ~ hwy.factor, data=mpg, xlab="Highway MPG", ylab="# Cylinders", cex.lab=1.25)

# fit model
fit = multinom(hwy.factor ~ trans + cyl + displ, data=mpg)

#Uncertainty very similar to logit
exp(coef(fit)) #these numbers are all below 1 -> odds go down as cyl, displ, go up. But manuals have *worse* MPG? Why? Answer: holding all else fixed!
exp(confint(fit))

mpg_2 = mpg %>% filter(cyl==6, displ==3) # fix other vars.
table(mpg_2$trans, mpg_2$hwy.factor)

# odds(medium/low) under manual: 317/94 = 3.37
#  odds(medium/low) under auto:917/181 = 5.06
# OR(manual|auto) ~= 0.66 (near 0.65 in fit output)

# However, 
# odds(high/med) under manual: 298/317 =  0.9400631
#  odds(high/med) under auto:  726/917 =  0.7917121
# OR(manual|auto) ~= 1.189873 (near 1.09 in fit output)


# Evaluate fit.
mlogit.probs = fit$fitted.values
head(mlogit.probs)
preds = predict(fit, newdata = mpg, type="class")
table(mpg$hwy.factor, preds)

# print(rowSums(mlogit.probs))  # what will this print?
par(mfrow=c(1,4), mar=c(5, 3, 3, .5))
boxplot(mlogit.probs[,"low"] ~ mpg$hwy.factor, xlab="", ylab="", main="Predicted P(low)", cex.lab=1.5, cex.main=1.5, ylim=c(0,1), cex.axis=1.25)
boxplot(mlogit.probs[,"medium"] ~ mpg$hwy.factor, xlab="", ylab="", main="P(medium)", cex.lab=1.25, cex.main=1.5, ylim=c(0,1), cex.axis=1.25)
boxplot(mlogit.probs[,"high"] ~ mpg$hwy.factor, xlab="", ylab="", main="P(high)", cex.lab=1.25, cex.main=1.5, ylim=c(0,1), cex.axis=1.25)
boxplot(mlogit.probs[,"ultra"] ~ mpg$hwy.factor, xlab="", ylab="", main="P(ultra)", cex.lab=1.25, cex.main=1.5, ylim=c(0,1), cex.axis=1.25)


rm(list=ls())
# Poisson regression. Food Inspections
ins = read.csv("FoodInspections_CHI.csv")
head(ins)
View(ins)

ins %>% group_by(Zip) %>% summarize(total_inspections=sum(num_inspect))

ins2 = subset(ins, num_inspect > 10)
ins2[which.min(ins2$Succ), ] # what's this?

ins$Zip = as.factor(ins$Zip)
fit = glm(num_inspect ~ . - DBA.Name - Address - Succ, data=ins, family="poisson") # poisson regression
summary(fit)

