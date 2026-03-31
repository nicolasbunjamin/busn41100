#' 41100 Applied Regression Class
#' Panos Toulis, panos.toulis@chicagobooth.edu
#' R Review Session 5
#' 
#' 
rm(list=ls())
#' Task list
#' 1. F-test and Breusch-Pagan
#' 2. Regression trees vs Linear Regression
#' 2. Cross validation (CV)


# 1. F-test and BP test.

# F-test: Is the regression worthwhile at all, or just predict by mean Y?
house = read.csv("Ames_house41100.csv")
head(house)
reg = lm(Price ~ ., house)
summary(reg)
# p-value for F-test =0. So at least one X is significant.
par(mfrow=c(2, 2))
plot(reg, pch=20)  # We observe heteroskedasticity. How to test for it?

# Test for homoskedacitity: BP test
#  test if all betas in e^2 ~ X1 + X2 + ... are 0
library(car)
ncvTest(reg) # pvalue=0. Reject the null of homoskedacitity.

# Essentially an F-test:
house$e2 = (reg$residuals)^2
reg1 = lm(e2 ~ .- Price, house) # e^2 ~ x1+x2+x3... 
summary(reg1) # F-test p-value=0. So X is predictive of residuals^2. So there is heteroskedasticity.

  
# 2. Regression trees vs Linear Regression. 
#    This shows that the model selection tools extend beyond MLR models.
ad = read.csv("Advertising.csv")
head(ad)
reg0 = lm(sales ~., data=ad) # reg0 = MLR
summary(reg0)


library(tree) # install.packages("tree") 
## 
# reg1 = tree(sales ~ .^2, data=ad)   --- doesn't work!
reg1 = tree(sales ~., data=ad)  # reg1 = fits a regression tree.
summary(reg1)
par(mfrow=c(1, 1))
plot(reg1)
text(reg1)
title("advertising tree")


# How well are we doing?
X = ad[,-4] # remove outcome
yhat_tree = predict(reg1, newdata = X)  # Y_hat from regression tree
yhat_reg = reg0$fitted.values       # Y_hat from MLR

## R^2 
cor(ad$sales, yhat_reg)^2
cor(ad$sales, yhat_tree)^2 # better R^2 for tree

plot(ad$sales, yhat_tree, col="blue", pch=20, ylab="predicted Y (Y^)")
points(ad$sales, yhat_reg, col="red", pch=20)
abline(0, 1, col="gray")
legend("bottomright",  legend=c("tree", "MLR"), fill = c("blue", "red"), lty = c(1, 1))
# Tree predictions: stepwise constant
# Variable significance/selection?  Not so easy with trees.



# Let's move on to generalization error.
# 3. Cross-validation!
num_folds = 10
set.seed(41100)
# 1. Create folds. 
#  Goal: Create "folds" vectors such that folds[i] 
#        will tell us which fold datapoint i is in.
I = seq(1, nrow(ad))  # 1, 2, 3....200, datapoint indexes.
folds = as.numeric(cut(I, num_folds))  #  = 1 1 1 1 1 2 2 2 2 3 3 3 3....
folds = sample(folds)  # Shuffle folds. Now folds[i] in {1, 2, .., num_folds} tells us which fold datapoint i is in.

# 2. Main loop
mse_matrix = matrix(0, nrow=0, ncol=2)
colnames(mse_matrix) = c("regression", "tree")  
#' mse_matrix will store all the MSE results. It is 10 x 2: #fold x #Y
#' Row indicates fold iteration, and column indicates method.
  
for(k in 1:num_folds) {
  
  # Fold k will be for testing. 
  # All else will be for training.
  index_train = which(folds != k)
  index_test = which(folds == k)
  
  data_train = ad[index_train,]
  
  # test data
  Xtest = X[index_test,]
  Ytest = ad$sales[index_test]
  
  # 2.1 Train on training set.
  # reg_k = lm(sales ~ ., data=data_train)
  reg_k = lm(sales ~ .^2, data=data_train)
  tree_k = tree(sales~ ., data=data_train)
 
  # 2.2 Predict on testing set.
  yhat_reg = predict(reg_k, newdata = Xtest)
  yhat_tree = predict(tree_k, newdata = Xtest)
  
  # 2.3 Evaluate MSE on fold k.
  mse_reg = mean((Ytest - yhat_reg)^2)
  mse_tree = mean((Ytest - yhat_tree)^2)
  
  # 3. Store results
  mse_matrix = rbind(mse_matrix, c(mse_reg, mse_tree))
  
}

print(mse_matrix)
print(colMeans(mse_matrix)) # Tree wins here. 
# However, there is randomness. A different fold construction could lead to different results. 
# A naive way to see: two-sample t-test for significant difference

t.test(mse_matrix[,1], mse_matrix[,2])
# no difference between MLR and Tree from t-test (not big sample / no differenc)

# Try MLR with interactions. What happens?


