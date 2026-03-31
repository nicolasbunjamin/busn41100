## Live code for Week 5.
## Panos Toulis, panos.toulis@chicagobooth.edu
#
#
rm(list=ls())

############################################
#  1. R^2
############################################
ad = read.csv("Advertising.csv", stringsAsFactors = T)
reg = lm(sales ~ TV, data=ad)
summary(reg)
sr = summary(reg)
sr$r.squared
sr$adj.r.squared
# def: cor(Y, Y^)^2
cor(ad$sales, reg$fitted.values)^2

#  alt def: 1-SSe/SSy
1 - sum(reg$residuals^2) / sum( (ad$sales - mean(ad$sales))^2)

ad$bogus = rnorm(length(ad$TV))
reg = lm(sales ~ TV + bogus, data=ad)
summary(reg)$r.sq

############################################
#  2. F-test
############################################
reg = lm(sales ~ ., data=ad)
summary(reg)
r2 = summary(reg)$r.sq
r2 * (200 - 4) / ((1-r2) * (4-1))
hist(rf(1e4, df1=3, df2=196))

# Multicollinearity 
rm(list=ls())
n = 200
x1 = rnorm(n)
x2 = x1 + 0.001*rnorm(n) # x1,x2 very highly correlated
cor(x1,x2)
y = 2*x1 - x2 + 0.2*rnorm(n)
fit = lm(y ~ x1+x2)
summary(fit)
cor(y, fit$fitted.values)

# Extension
ad = read.csv("Advertising.csv", stringsAsFactors = T)
reg0 = lm(sales ~ TV + radio, data=ad)
summary(reg0)$r.squared
reg1 =  lm(sales ~ ., data=ad)
summary(reg1)$r.squared

anova(reg0, reg1)

# Checking whether bigger model is better
reg2 = lm(sales ~ .^2, data=ad)  # Include all interactions
summary(reg2) 
anova(reg1, reg2)

# Bigger is not better
ad$bogus1 = rnorm(200)
ad$bogus2 = rnorm(200)
ad$bogus3 = rnorm(200)
regBogus = lm(sales ~ ., data=ad)
anova(reg1, regBogus)

############################################
#  3. Multiple testing
############################################
# X = 100 x 22 matrix. 1 column is one variable.
rm(list=ls())
set.seed(41100)
n = 300
X = cbind(1, matrix(rnorm(n * 19), nrow=n, ncol=19)) # 1000 x 20

Y = rnorm(n)  #  no X is significant
summary(lm(Y ~ X + 0)) # X already includes intercept

summary(lm(Y ~ X[,11]))

# Familywise error rate
fwer = replicate(1e4, {
  Y = rnorm(n)
  s = summary(lm(Y ~ X))
  any(s$coefficients[, 4] <= 0.05)
})

mean(fwer) # FWER = 63%

## Bonferroni
bon = replicate(1e4, {
  Y = rnorm(n)
  s = summary(lm(Y ~ X))
  any(s$coefficients[, 4] <= 0.05 / 20)
})

mean(bon)  # FWER with Bonferroni correction

############################################
#  4. AIC
############################################
rm(list=ls())
ad = read.csv("Advertising.csv")
reg = lm(sales ~ ., ad)
AIC(reg)
RSS = sum((ad$sales - reg$fitted.values)^2)
s = summary(reg)$sigma
n = nrow(ad)
2 * length(reg$coefficients) + 2 * n * log(2.5 * s) + RSS/s^2

## Small or big model?
reg0 = lm(sales ~ TV, ad)
reg1 = lm(sales ~ ., ad)
AIC(reg0) # only TV
AIC(reg1) # all parameters

# Large X example
rm(list=ls())
set.seed(41100)
n = 300
X = cbind(1, matrix(rnorm(n * 19), nrow=n, ncol=19)) # 1000 x 20
Y = rnorm(n)  #  no X is significant
reg1 = lm(Y ~ X + 0) # 
reg2 = lm(Y ~ 1) # only intercept
AIC(reg1)
AIC(reg2) # smaller is better

par(mfrow=c(1, 1))
plot(reg0$fitted.values, Y, pch=20, col="red", xlab="Y^", ylab="Y")
points(reg1$fitted.values, Y, pch=20, col="blue")
legend("topleft", legend=c("22-param model", "2-param model"), fill = c("red", "blue"))


# AIC proper use

# AIC
set.seed(41100)
x1 = runif(1000)
x2 = runif(1000)
y = 1 + x1 + rnorm(1000)

model1 = lm(y ~ x1) # correct model
model2 = lm(y ~ x2) # misspecified model

AIC(model1); # 2842.681
AIC(model2) # 2961.096
# Model 1 is much better in terms of AIC.

# Important: Remember to compare on same data.
# e.g., 
model2 = lm(sample(y, 20) ~ sample(x2, 20)) # misspecified model but on much fewer samples!
AIC(model1); # 2842.681
AIC(model2) # 60.92521    
# AIC_2 << AIC_1. Shouldn't be a surprise! Fewer datapoints means fewer mistakes in total 
# even for a very bad model!


############################################
#  5. Stepwise regression
############################################
dat = as.data.frame(X, Y=Y)
null = lm(Y ~ 1, data=dat)
all = lm(Y ~ ., data=dat)
step(null, scope=list(lower=null, upper=all), direction="forward")


# IMDB data.
rm(list=ls())
preprocess_imdb= function() {
  library(dplyr)
  imdb_all = read.csv("imdb_large.csv")
  imdb_all$movie_code = 1:nrow(imdb_all)
  
  # 1. select some key variables
  imdb = imdb_all %>% select(c(movie_code, director_facebook_likes, actor_1_facebook_likes, cast_total_facebook_likes, 
                           duration, title_year, gross, genres, country, budget, 
                           imdb_score, movie_title))
  # 2. remove incomplete observations
  imdb = imdb %>% na.omit
  
  # EDA  
  plot(imdb$budget, imdb$gross)  # > we find some outliers! What is going on?
  
  # Let's keep only US-made movies.
  imdb = imdb %>% filter(country=="USA")
  head(imdb)
  head(imdb %>% arrange(desc(budget)) %>% select(movie_title, country, budget))
  
  # log?
  imdb = imdb %>% mutate(log_gross=log(gross), log_budget=log(budget), 
                         log_d_likes=log(director_facebook_likes+1), 
                         log_a_likes=log(actor_1_facebook_likes+1), 
                         log_cast_likes=log(cast_total_facebook_likes+1))
  # remove remaining
  imdb = imdb %>%  select(-c(gross, budget, director_facebook_likes, actor_1_facebook_likes, 
                             cast_total_facebook_likes , movie_title, country))
  
  plot(imdb$log_budget, imdb$log_gross, pch=20) #  better.
  
  reg0 =  lm(log_gross ~., data=imdb)
  summary(reg0)  # genre is complicated categorical variable.
  
  # Let's see how many are useful.
  as.numeric(table(imdb$genres))
  
  # Let's grab only the particular genres.
  main_genres = sapply(imdb$genres, function(s) {
    v = strsplit(s, "\\|")[[1]]  # split all subgenres. Keep the first two.
    return(as.character(v[1]))
  })
  main_genres = unique(as.vector(main_genres))
  main_genres
  
  # Let's transform this into dummy variables.
  for(g in main_genres) {
    x = paste("Is",g,sep = "")
    imdb[[x]] = sapply(imdb$genres, function(s) {
      length(grep(g, s)) > 0
    })
  }
  
  # GPT code. Prompt: In R, I have a dataframe with a column "Genre" that is a character that concatenates separate words by "|". Suppose the words come from some fixed dictionary. Create one binary column for each word in the dictionary named "IsX" which will be TRUE if "Genre" contains the word "X" and FALSE if it does not contain it.
  # (Didn't work.)
  # dictionary = c("Action", "Adventure", "Comedy", "Drama", "Horror", "Romance", "Sci-Fi")
  # df = imdb %>% separate(genres, into = dictionary, sep = "\\|", fill = "right", remove = FALSE) 
  # ...but could do:
  #dictionary = c("Genre1", "Genre2", "Genre3", "Genre4")
  #df = imdb %>% separate(genres, into = dictionary, sep = "\\|", fill = "right", remove = FALSE) 
  
  imdb = imdb %>% select(-genres)
  
  # Highest-ROI Action-Adventure?
  imdb %>% filter(IsAction, IsAdventure) %>% 
           mutate(ROI=exp(log_gross - log_budget)) %>% 
           arrange(desc(ROI)) %>% select(movie_code, ROI) %>% 
           left_join(imdb_all, by="movie_code") %>% 
           select(movie_title, title_year, gross, budget, actor_1_name, director_name, ROI) %>% 
           head(., 10)
  
  # Highest-ROI Crime-Mystery
  imdb %>% filter(IsCrime, IsMystery) %>% 
    mutate(ROI=exp(log_gross - log_budget)) %>% 
    arrange(desc(ROI)) %>% select(movie_code, ROI) %>% 
    left_join(imdb_all, by="movie_code") %>% 
    select(movie_title, title_year, gross, budget, actor_1_name, director_name, ROI) %>% 
    head(., 10)
  
  # Highest-ROI Animation
  imdb %>% filter(IsAnimation) %>% 
    mutate(ROI=exp(log_gross - log_budget)) %>% 
    arrange(desc(ROI)) %>% select(movie_code, ROI) %>% 
    left_join(imdb_all, by="movie_code") %>% 
    select(movie_title, title_year, gross, budget, actor_1_name, director_name, ROI) %>% 
    head(., 10)
  
  # Also, let's change year a bit.
  table(imdb$title_year)
  z = (imdb$title_year  - 1900)
  z  = z - z %% 10
  z[which(z >= 100 & z < 110)] = 2000
  z[which(z >= 110)] = 2010
  release = factor((imdb$title_year > 1980) + (imdb$title_year > 2000), 
                   labels = c("pre1980", "modern", "post2000"))
  
  imdb =  imdb %>% mutate(release=release) %>%
    select(-c(title_year, duration))
  
  return(imdb)
}

imdb = preprocess_imdb()
head(imdb)
imdb$movie_code= NULL

# first model (Week 1)
reg_week1 = lm(log_gross ~ log_budget, data=imdb)
summary(reg_week1)  # genre is complicated categorical variable.

reg1 =  lm(log_gross ~., data=imdb)
summary(reg1)
length(coef(reg1))
# Why is modern release worse? Perhaps older movies that 'survived' in the dataset are also the most succesful ones.


 # Those with many likes tend to be the successful ones.
AIC(reg_week1)
AIC(reg1)  # much better!

reg2 =  lm(log_gross ~.^2, data=imdb)
summary(reg2)
length(coef(reg2))

anova(reg1, reg2)
## Compare base model with full model.
base = lm(log_gross ~ 1, data=imdb)
summary(base)
reg1 = lm(log_gross ~., data=imdb)
summary(reg1)
length(coef(reg1))

reg2 = lm(log_gross ~ .^2, data=imdb)
summary(reg2)
length(coef(reg2))

anova(reg1, reg2)

# stepwise regression
out = step(base, scope=list(lower=base, upper=reg2), direction="forward")
out_example = step(base, scope=list(lower=base, upper=reg1), direction="forward")

full = reg2
reg_step = out
length(coef(full))  # size of full model
length(coef(reg_step)) # size of stepwise-reduced model
summary(reg_step)
AIC(reg_step)  # much better than all else.
AIC(full)
AIC(reg1)

## Compare base model with full model + interactions.
base = lm(log_gross ~ 1, data=imdb)
out = step(base, scope=list(lower=base, upper=reg2), direction="forward")

reg_step = out
length(coef(reg2))  # size of full model
length(coef(reg_step)) # size of stepwise-reduced model
summary(reg_step)
AIC(reg_step)  # much better than all else.
AIC(full)
AIC(reg1)

# Surprising result about releasemodern:IsWestern
imdb = preprocess_imdb()
imdb %>% filter(release=="modern", IsWestern) %>% 
  arrange(desc(log_gross)) %>% select(movie_code, log_gross) %>% 
  left_join(imdb_all, by="movie_code") %>% 
  select(movie_title, title_year, gross, budget, actor_1_name, director_name) %>% 
  head(., 20)

# https://collider.com/western-unexpected-golden-age-1990s/ "Westerns Had an Unexpected Golden Age in This Decade"

############################################
# 6. MSE + Generalization error
############################################

# Overfitting example
rm(list=ls()) # remove all objects from environment
credit = read.csv("Credit.csv")
attach(credit)
# I = sample(which(Balance > 0), size=40, replace=F)
I = c(323, 183, 252, 187, 316, 318, 330, 303, 220, 13, 151, 213, 1,  14,  20,  98, 232, 219, 352, 
      75,  60, 227, 386, 325, 279, 197,  10,  27, 375,  81, 43, 123,  21, 192, 292, 359, 397, 145, 391, 312)
Y = Balance[I]
X = Rating[I]
np = 20
PolyX = matrix(0, nrow=length(I), ncol=np)
for(i in 1:np) { PolyX[, i] = X^(i-1) }
regN = lm(Y ~ PolyX + 0) # Y ~ X + X^2 + X^3+....X^20
reg = lm(Y ~ X) # Y ~ X

# All our tools show that the big model is better.
summary(regN)$r.sq
summary(reg)$r.sq
AIC(regN)
AIC(reg)
mean((regN$fitted.values - Y)^2)
mean((reg$fitted.values - Y)^2)

# 5-fold cross validation (CV)
# Model 1: Y ~ X.  (SLR)
# Model 2: Y ~ PolyX. (20-deg poly)
Ind = 1:length(Y) # data point indices
folds = sample(cut(Ind, breaks = 5, labels=1:5)) # split data randomly into folds.
colnames(PolyX) = paste("x.", seq(0, ncol(PolyX)-1),sep="")
dat = data.frame(y=Y, x=X, PolyX[,-c(1,2)])  # put everything together

MSE_results = matrix(0, nrow=0, ncol=2)
colnames(MSE_results) = c("20-deg", "SLR")
for(ifold in 1:5) {
  
  test = which(folds==ifold)
  train = setdiff(Ind, test)
  
  # Train
  reg = lm(y ~ x, data=dat[train,])   # simple
  regN = lm(y ~ ., data=dat[train,])  # big model
  
  # Test
  Yhat = predict(reg, newdata = dat[test,])
  YhatN = predict(regN, newdata = dat[test,])

  # Store MSE in fold.
  MSE_results = rbind(MSE_results, c( mean((YhatN - Y[test])^2), mean((Yhat - Y[test])^2)) )
}

MSE_results
# CV 
colMeans(MSE_results)

##  Example: Cross-validation using a package.
rm(list=ls())
library(dplyr)
house = read.csv("AmesHousing.csv", stringsAsFactors = T)
house = house %>% select(-c(Order, PID, Lot.Frontage, Alley, Fireplaces, Fireplace.Qu, Pool.QC, Fence, Misc.Feature, Lot.Area))
house = house %>% na.omit

CV_models = function(dat, model1, model2, K=5, outcome="Y") {
  Ind = 1:nrow(dat) # data point indices
  folds = sample(cut(Ind, breaks = K, labels=1:K)) # split data randomly into folds.
  MSE_results = matrix(0, nrow=0, ncol=2)
  colnames(MSE_results) = c("model1", "model2")
  
  for(ifold in 1:K) {
    
    print(paste("Fold = ", ifold))
    test = which(folds==ifold)
    train = setdiff(Ind, test)
    
    dat_train =dat[train,]
    dat_test = dat[test,]
    
    # needed
    for(j in 1:ncol(dat)) {
      if(is.factor(dat[,j])) {
        dat_train[,j] = factor(dat_train[,j], levels = levels(dat[,j]))
        dat_test[,j] = factor(dat_test[,j], levels = levels(dat[,j]))
        # Check whether we have problems in factor j
        problem_i = which(as.numeric(table(dat_train[,j]))==0)
        if(length(problem_i) > 0) {
          L = levels(dat_train[,j])[problem_i]
          for(el in L) {
            # print(paste("> Fixing factor", j, " (", colnames(dat)[j],") with problematic levels."))
            m = which(dat[,j]==el)
            dat_train = rbind(dat_train, dat[m, ]) # add this datapoint back
          }
        }
      }
    }
    
    # Train
    reg1 = lm(formula(model1), dat_train)   # simple model
    reg2 = lm(formula(model2), dat_train)  # big model
    
    # Test
    Yhat1 = predict(reg1, newdata = dat_test)
    Yhat2 = predict(reg2, newdata = dat_test)
    
    # Store MSE in fold.
    Ytest = dat[[outcome]][test]
    MSE_results = rbind(MSE_results, c( mean((Yhat1 - Ytest )^2), mean((Yhat2 - Ytest )^2)) )
  } 
  log_mse = log(MSE_results)
  print(log_mse)
  colMeans(log_mse)
}

## Compare models in Housing example using CV and function above.
house = rename(house,c('Y'='SalePrice')) # rename SalePrice->Y
base = lm(Y ~ 1, house)
full = lm(Y ~ ., house)
step.model = step(base, scope=list(lower=base, upper=full), direction="forward")

length(coef(full)) # 241 variables in full model
length(coef(step.model)) # 162 variables in step model

CV_models(house, base, full, K=10)
CV_models(house, step.model, full, K=10)

############################################
# 7. LASSO
############################################
# adapted from http://www4.stat.ncsu.edu/~post/josh/LASSO_Ridge_Elastic_Net_-_Examples.html
library(MASS)  # Package needed to generate correlated predictors
library(glmnet)  # Package to fit ridge/lasso/elastic net models
# Generate data
set.seed(41100)
n = 1000  # Number of observations
p = 5000  # Number of predictors included in model
X = matrix(rnorm(n*p), nrow=n, ncol=p)
Y = rowSums(X[,1:5]) + .2 * rnorm(n)

# MLR
reg = lm(Y ~ X)  # overfitting
summary(reg)
summary(reg)$r.sq  # this is great, of course
par(mfrow=c(1, 1))
plot(reg$fitted.values, Y, pch=20, col="blue")  

# Running lasso
library(glmnet)
out = cv.glmnet(X, Y)
I = which(coef(out) != 0) # which variables are nonzero
print(I)  #   LASSO finds the significant variables.  ("variable/feature selection")
reg1 = lm(Y ~ X[, I])  # run classical LS with selected variables.
summary(reg1)
# 

par(mfrow=c(1, 2))
plot(out)
lfit = glmnet(X, Y)
plot(lfit, xvar="lambda")


#######################
# LASSO on IMDB
#######################
rm(list=ls())
library(dplyr)
imdb = preprocess_imdb()
imdb$movie_code = NULL
f = as.formula(log_gross ~ .^2)
X = model.matrix(f, imdb)[,-1] # remove intercept
Y = imdb$log_gross

library(glmnet)
out = cv.glmnet(X, Y) # Run lasso

I = which(coef(out) != 0)
I = I-1; I = I[-1]

Xsel_ = X[, I]  # Selected X
colnames(Xsel_) = colnames(X[, I])
reg_lasso = lm(Y ~ Xsel_)  # lasso model
summary(reg_lasso)
ncol(Xsel_)

reg_all = lm(log_gross ~ .^2, imdb )  # 
length(coef(reg_all))
length(coef(reg_lasso))
AIC(reg_all) 
AIC(reg_lasso)

summary(reg_all)

# Double descent phenomenon
# Load necessary libraries
# Libraries
rm(list=ls())
library(MASS)
library(ggplot2)

set.seed(42)

library(mvtnorm)
n = 100

results = matrix(0, nrow=0, ncol=2)
colnames(results) = c("p", "MSE")

for(p in seq(15, 200, by=25)) {
  z = replicate(500, {
    X = rmvnorm(n, mean=rep(0, p))
    X_test = rmvnorm(5*n, mean=rep(0, p))
    
    s = 12 # number of true signals
    beta_true <- c(runif(s, 1, 5), rep(0, p - s))
    
    y = X %*% beta_true + rnorm(n)
    y_test = X_test %*% beta_true + rnorm(n)
    
    b_min = as.vector(ginv(t(X) %*% X) %*% t(X) %*% y)
    # b_ols = as.vector(solve(t(X) %*% X) %*% t(X) %*% y)
    
    # sqrt(mean(y_test - X_test %*% b_ols)^2)
    sqrt(mean(y_test - X_test %*% b_min)^2)
  })
  results = rbind(results, c(p, mean(z)))
  plot(results[,1], results[,2], type="b", cex=2)
  print(results)
}


# Plot
ggplot(summ, aes(x = p)) +
  geom_ribbon(aes(ymin = test_lo, ymax = test_hi), alpha = 0.15) +
  geom_line(aes(y = test_mean, color = "Test Error"), linewidth = 1.1) +
  geom_line(aes(y = train_mean, color = "Train Error"), linewidth = 1.1) +
  geom_vline(xintercept = n_train, linetype = "dashed", alpha = 0.6) +
  annotate("text", x = n_train, y = max(summ$test_hi) * 0.8,
           label = "Interpolation threshold (p = n)", angle = 90, vjust = -0.4) +
  scale_y_log10() +
  labs(
    title = "Double Descent (Averaged over random draws)",
    subtitle = "Linear model, OLS for p≤n and minimum-norm interpolator for p>n",
    x = "Number of parameters (p)",
    y = "MSE (log scale)",
    color = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "top")

