##########################################################################
##	Class: BUS 41100 Applied Regression Analysis
##	Week 4
##	Panos Toulis
##
##	Data files:
##    - confood.csv
##    - Ames house data.
##.   - trade.csv
##.   - imports.csv
##########################################################################
## 1. Cleanup
rm(list=ls())

# Residual plots (stylized)
# install.packages("ggplot2")  # if needed
library(ggplot2)

set.seed(41100)
n <- 250

theme_mba <- theme_gray(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

# -------------------------
# 1) Nonlinearity (curvature)
# -------------------------
yhat <- seq(0, 10, length.out = n)
e <- 0.6*(yhat - 5)^2 - 3 + rnorm(n, sd = 1.2)
df1 <- data.frame(yhat = yhat, e = e)

p1 <- ggplot(df1, aes(x = yhat, y = e)) +
  geom_point(size = 2, alpha = 0.85) +
  geom_hline(yintercept = 0, linewidth = 0.7) +
  labs(
    title = "",
    x = "Fitted values (ŷ)",
    y = "Residuals (e)"
  ) +
  theme_mba

# -------------------------
# 2) Heteroskedasticity (funnel)
# -------------------------
yhat <- seq(0, 10, length.out = n)
sigma <- 0.2 + 0.35*yhat
e <- rnorm(n, sd = sigma)
df2 <- data.frame(yhat = yhat, e = e)

p2 <- ggplot(df2, aes(x = yhat, y = e)) +
  geom_point(size = 2, alpha = 0.85) +
  geom_hline(yintercept = 0, linewidth = 0.7) +
  labs(
    title = "",
    x = "Fitted values (ŷ)",
    y = "Residuals (e)"
  ) +
  theme_mba

# -------------------------
# 3) Missing groups / segmentation (bands)
# -------------------------
yhat <- seq(0, 10, length.out = n)
group <- rbinom(n, 1, 0.5)
e <- rnorm(n, sd = 0.7) + (group*2 - 1)*1.8
df3 <- data.frame(yhat = yhat, e = e, group = factor(group))

p3 <- ggplot(df3, aes(x = yhat, y = e, color = group)) +
  geom_point(size = 2, alpha = 0.85) +
  geom_hline(yintercept = 0, linewidth = 0.7) +
  labs(
    title = "",
    x = "Fitted values (ŷ)",
    y = "Residuals (e)",
    color = "Group"
  ) +
  theme_mba

# -------------------------
# 4) Influential observation (one extreme point)
# -------------------------
yhat <- seq(0, 10, length.out = n)
e <- rnorm(n, sd = 0.8)
df4 <- data.frame(yhat = yhat, e = e)

df4_out <- data.frame(yhat = 10.5, e = 6.5)

p4 <- ggplot(df4, aes(x = yhat, y = e)) +
  geom_point(size = 2, alpha = 0.85) +
  geom_point(data = df4_out, aes(x = yhat, y = e),
             shape = 4, stroke = 1.4, size = 5) +  # big "x"
  geom_hline(yintercept = 0, linewidth = 0.7) +
  labs(
    title = "",
    x = "Fitted values (ŷ)",
    y = "Residuals (e)"
  ) +
  theme_mba

# -------------------------
# 5) Dependence (serial correlation over time/order)
# -------------------------
t <- 1:n
rho <- 0.9
eps <- rnorm(n, sd = 0.6)
e <- numeric(n)
for (i in 2:n) e[i] <- rho*e[i-1] + eps[i]
df5 <- data.frame(t = t, e = e)

# cluster errors
set.seed(41100)
n = 1000
ngroups = 2
g = sample(c(rep(1, 0.9*n), rep(2, 0.1*n)))
eps = rnorm(n)
sep = 1
u_e = runif(ngroups, min=-sep, max=sep)
u_x = runif(ngroups, min=-sep, max=sep)

eps_group= (0.01*(g==2)+1)*u_e[g]
x = runif(n) + u_x[g]

y = -1 + 0*x + eps_group + eps
summary(lm(y~x)) 
plot(x,y, col=g, pch=20)

df5 = data.frame(x=x, e=residuals(lm(y ~ x*factor(g))), group=g)
e = residuals(lm(y~ x*factor(g)))
summary(lm(e[g==1] ~ x[g==1]))
summary(lm(e[g==2] ~ x[g==2]))

p5 <- ggplot(df5, aes(x = x, y = e, col=factor(group))) +
  geom_point(size = 2, alpha = 0.85) +
  geom_hline(yintercept = 0, linewidth = 0.7) +
  labs(
    title = "",
    x = "Observation order / time",
    y = "Residuals (e)"
  ) + theme_mba

# Print to viewer
p1; p2; p3; p4; p5

# Save PNGs (optional)
ggsave("gg_residual_1_nonlinearity.png", p1, width = 7, height = 4.5, dpi = 220)
ggsave("gg_residual_2_heteroskedasticity.png", p2, width = 7, height = 4.5, dpi = 220)
ggsave("gg_residual_3_missing_groups.png", p3, width = 7, height = 4.5, dpi = 220)
ggsave("gg_residual_4_influential.png", p4, width = 7, height = 4.5, dpi = 220)
ggsave("gg_residual_5_dependence.png", p5, width = 7, height = 4.5, dpi = 220)


############################################
# 2.   Studentized residuals
############################################
par(mfrow=c(1, 1))
par(mar=rep(4, 4))
house = read.csv("Ames_house41100.csv")
fit = lm(Price ~ TotalSF, data=house)

par(mar=rep(6,4))
plot(house$TotalSF, residuals(fit), pch=20, cex.lab=2, xlab="TotalSF (X)", 
     ylab="residuals (e)", col="blue")
abline(h=0, col="gray", lty=3, lwd=2)

fit = lm(Price ~ ., data=house)
par(mar=rep(6,4))
plot(fit$fitted.values, residuals(fit), pch=20, 
     cex.lab=2, xlab="fitted values (Y^)", col="blue", 
     ylab="residuals (e)")
abline(h=0, col="gray", lty=3, lwd=2)

e = fit$residuals # residuals
h = hatvalues(fit) #  leverage scores
s = summary(fit)$sigma # residual standard error
e_stud = e / (s*sqrt(1-h)) # manual studentized residuals
e_stud2 = rstudent(fit) # ..from R

hist(e_stud, col="blue",  breaks=25, freq = F)

# overlay density of N(0,1)()
xval = seq(-4, 4, length.out=1e3)
# overlay t-distribution density
dens = dt(xval, df=nrow(house)-1)
lines(xval, dens, col="red", lwd=3)

# Using ChatGPT
# Prompt: 
# In R, load data from "Ames_house41100.csv" , then run linear regression of Price on TotalSF. Then, plot a histogram of the studentized residuals and overlay the density of the standard normal."

# Load necessary libraries
library(ggplot2)
library(dplyr)

# Load the data
data <- read.csv("Ames_house41100.csv")

# Run linear regression of Price on TotalSF
lm_model <- lm(Price ~ TotalSF, data = data)

# Calculate the studentized residuals
studentized_residuals <- rstandard(lm_model)

# Create a data frame for the residuals
residual_data <- data.frame(Residuals = studentized_residuals)

# Create a histogram with overlay
ggplot(residual_data, aes(x = Residuals)) +
  geom_histogram(binwidth = 0.1, fill = "blue", color = "black", alpha = 0.7) +
  stat_function(fun = dnorm, args = list(mean = 0, sd = 1), color = "red", size = 1) +
  labs(title = "Histogram of Studentized Residuals",
       x = "Studentized Residuals",
       y = "Frequency")

# Mistake! 
# Prompt: Correct the histogram to measure density rather than count. Then, overlay the density of a standard normal.
ggplot(residual_data, aes(x = Residuals)) +
  geom_histogram(aes(y = ..density..), binwidth = 0.1, fill = "blue", color = "black", alpha = 0.7) +
  stat_function(fun = dnorm, args = list(mean = 0, sd = 1), color = "red", size = 1) +
  labs(title = "Histogram of Studentized Residuals with Standard Normal Overlay",
       x = "Studentized Residuals",
       y = "Density")

############################################
# 3. ..or do the Q-Q plot
############################################
qqnorm(rstudent(fit), col="blue", pch=20)
abline(0, 1, lwd=2)

# x-axis = quantiles of the theoretical N(0,1) distribution.
# y-axis = quantiles of sample.
# Quantile-Quantile (QQ) plots are very useful to compare distributions visually.

############################################
# 4. Q-Q plots of different distributions
############################################
par(mfrow=c(2, 3))
z = rnorm(1000)
e = rexp(1000)
t = rt(1000, df=5)

hist(z, breaks=30, col="green", main="normal")
hist(e, breaks=30, col="blue", main="exponential")
hist(t, breaks=30, col="purple", main="t-distribution")

qqnorm(z, pch=20, col="green")
abline(0, 1, lwd=2)
qqnorm(e, pch=20, col="blue", ylim = c(-4, 4))
abline(0, 1, lwd=2)
qqnorm(t, pch=20, col="purple")
abline(0, 1, lwd=2)

shapiro.test(rstudent(fit)) # Shapiro-Wilk test of normality

############################################
# 5. Leverage/Outliers
############################################
par(mfrow=c(1, 1))
x = c(-1.5, -4, -3, -2, -1, 0, 1, 1.5, 10)
y =  c(1.5, 5.1, .73, -.04, -1.44, -1.32, -2, -4.5, 20)
plot(x, y, pch=20)
n = length(x)
lev = (1/n) + (x - mean(x))^2 / ((n-1) * var(x))
print("Most influential -> least influential")
print(rev(order(lev)))

# get leverage scores using R
reg = lm(y ~x)
hatvalues(reg)

# Influence plots
# home-made: plot e ~ y^ with size proportional to leverage.
par(mfrow=c(1, 1))
plot(x, y, cex=2+0 * lev, pch=20, 
     xlim=c(min(x), max(x)), ylim=c(min(y), max(y)+4), cex.lab=2.5)
text(x+0.1, y+2, cex=2, labels=seq(1, n), col="red")

# R (same idea):
# install.packages("car")
library(car)
reg = lm(y ~ x)
influencePlot(reg, col="blue")
cooks.distance(reg) # Cook's distance. Measures size of residual + leverage.
# This is used by default by statistical software to measure influence of a datapoint.
# The larger this is, the more influential the datapoint.

### Covid Data
rm(list=ls())
par(mfrow=c(1, 1))
library(dplyr)
coronavirus = read.csv("owid-covid-data.csv")
table(coronavirus$location)  
#' (a) includes 586 instances of "Africa".
continents = unique(coronavirus$continent) # contains all continents.
`%notin%` <- Negate(`%in%`)
coronavirus = coronavirus %>% filter(location %notin% continents) 
#' (b) at least location does not refer to a continent now.

#' Get code from slides.
coronavirus = coronavirus %>% select(location, human_development_index, total_cases, total_deaths)
coronavirus = coronavirus %>% na.omit
df = coronavirus %>% group_by(location) %>%
  summarise(hdi=100*max(human_development_index),
            mortality_rate=100*max(total_deaths) / max(total_cases))
head(df)
plot(mortality_rate ~ hdi, df, cex=0.5, pch=20)
with(df, text(hdi, mortality_rate + 0.5, df$location, cex=0.8, col="red"))
summary(lm(mortality_rate ~ hdi, data=df))
#' (c) Country is Vanuatu, a gorgeous archipelago in the Pacific. Let's investigate.
#' Count deaths/cases in Vanuatu.
coronavirus %>% filter(location=="Vanuatu") %>% summarize(cases=max(total_cases), 
                                                          deaths=max(total_deaths))
#' Turns out there were only 4 cases and 1 death = 25% mortality!
#' The other country is Yemen. Let's remove both and run analysis again.
df = coronavirus %>% filter(location %notin% c("Yemen", "Vanuatu")) %>% group_by(location) %>% 
  summarise(hdi=100*max(human_development_index),
            mortality_rate=100*max(total_deaths) / max(total_cases))
plot(mortality_rate ~ hdi, df, cex=0.5)
with(df, text(hdi, mortality_rate, df$location, cex=0.6, col="red"))

fit = lm(mortality_rate ~ hdi, df)  # new slope is half compared to before.
abline(fit, col="blue", lwd=3)  
fit


############################################
# 6. Heteroskedasticity
############################################
rm(list=ls())
house = read.csv("Ames_house41100.csv")
plot(Price ~ TotalSF, data=house, pch=20, main="house data")

plot_segment = function(size) {
  # Plots min,max price for given size.
  size_stats = with(house, summary(Price[which(abs(TotalSF - size) < 100)]))
  min_price = size_stats[1]
  max_price = size_stats[6]
  segments(size, min_price, size, max_price, col="red", lwd=3)
  text(size, min_price-20000, 
       paste("range= $",round((max_price-min_price)/1e6,2),"mil."),
       col="red", cex=1.1)
}
plot_segment(1000)
plot_segment(2000)
plot_segment(3000)
plot_segment(4000)

# Heteroskedasticity through boxplots
Size = cut(house$TotalSF,  breaks = 3, labels = c("small", "medium", "large"))
boxplot(house$Price ~ Size, main="Price by size")

## How to test for heterogeneity?
# 1. visualize
fit = lm(Price ~ TotalSF, data=house)
plot(house$TotalSF, rstudent(fit), pch=20)
abline(h=0, col="gray", lty=3, lwd=2)

# 2. Another regression
summary(lm(fit$residuals^2 ~ house$TotalSF))
# If this is significant, then there is a heteroskedasticity

# Simulation
rm(list=ls)
set.seed(41100)
par(mfrow=c(1, 1))
par(mar=rep(4, 4))
N = 1e3
x1 = rnorm(N, sd=1)
x2 = rnorm(N, sd=1)
mu_x  = -1 + 3 * x1 - 3 * x2
sigma_x = 0.1 + abs(mu_x)  # heteroskedastic noise
y = mu_x + rnorm(N, sd=sigma_x) # i.e., sigma depends on X
fit = lm(y ~ x1 + x2)
summary(fit)
yhat = fit$fitted.values
# In the plot we see a 'butterfly' plot suggesting heteroskedasticity.
plot(yhat, fit$residuals, pch=20, cex=0.5, col="blue", ylab="residuals",
     xlab="y_hat")
# 
# How to diagnose? Method (a) -- Visual test:
plot(yhat, sqrt(abs(fit$residuals)), pch=20, col="blue")
#
# Other test.
e2 = fit$residuals^2
reg_cv = lm(log(e2) ~ x1 + x2)
# Method (b): Formal test. 
library(car) ## need to install it first: install.packages("car")
ncvTest(fit) # If this rejects, then there is heteroskedasticity.

# Robust standard errors. Let's simulate 
# DGP: y depends weakly on x1, but the noise variance explodes with |x1|
# Classical OLS often finds significance; robust SEs do not

rm(list=ls())
set.seed(41100)
n  = 1000
x = rnorm(n)

# Strong heteroskedasticity tied to leverage
e = rnorm(n)
u = (0.2 + 6 * (x > 1.96)) * e

y  = -1 + 0 * x + u
plot(x, y, pch=20, cex.lab=2, cex=1.5)

fit = lm(y ~ x)
# Classical OLS (incorrectly small SEs)
summary(fit)
ncvTest(fit)

# Robust SEs (correct under heteroskedasticity)
library(lmtest)
library(sandwich)
coeftest(fit, vcov = vcovHC(fit))


############################################
# 7. Ideal diagnostic plot
############################################
N = 500
x1 = rnorm(N, sd=3)
x2 = rnorm(N, sd=6)
y = -1 + 3 * x1 - 1.5 * x2 + rnorm(N, sd=5)
fit = lm(y ~ x1 + x2)
par(mfrow=c(2, 2))
par(mar=rep(2, 4))
plot(fit, pch=20, col="blue")

############################################
# 8. Example
############################################
rm(list=ls())
ad = read.csv("Advertising.csv", stringsAsFactors = T)
head(ad)

pairs(ad, col="blue", pch=20)
adFit = lm(sales ~ ., data=ad)
par(mfrow=c(1, 1))
hist(rstudent(adFit), breaks=20, col="blue")
qqnorm(rstudent(adFit), col="blue", pch=20)
abline(0, 1, lwd=2)
#
influencePlot(adFit, col="blue", lwd=2)
#
im = influence.measures(adFit)
is_inf = apply(im$is.inf, 1, mean) > 0.1
cols = c("blue", "red")[is_inf + 1] # red = outlier
influencePlot(adFit, col=cols, lwd=2)
# Constant variance
plot(adFit$fitted.values, sqrt(abs(adFit$residuals)), 
     pch=20, cex=1.5, col="blue", xlab="yhat", ylab="sqrt(|e|)")
e2 =  adFit$residuals^2
varLm = lm(e2 ~ ad$TV + ad$radio + ad$newspaper)
summary(varLm)
varLm = lm(log(e2) ~ ad$TV + ad$radio + ad$newspaper)
summary(varLm)
ncvTest(adFit)

par(mfrow=c(2, 2))
adFit = lm(sales ~ ., data=ad)
plot(adFit, col="blue", pch=20)

## HOW TO FIX? Let's try some ideas.
# Model (i). original
ad = read.csv("Advertising.csv", stringsAsFactors = T)
adFit = lm(sales ~ ., data=ad)
plot(adFit, col="blue", pch=20) # bad diagnostics all around.

# Model (ii). let's remove datapoints 131, 6 
ad = ad[-c(6, 131), ]
par(mfrow=c(2, 2))
adFit = lm(sales ~ ., data=ad)
plot(adFit, col="blue", pch=20) 

ad = read.csv("Advertising.csv", stringsAsFactors = T)
# Model (iii) Interactions.
adFit = lm(sales ~ radio*newspaper + TV*radio, data=ad) # include all interactions
summary(adFit)
plot(adFit, col="blue", pch=20) 
  # -> Residual plot changed shape. Heteroskedasticity improved.

# Model (iv) Quadratic powers
ad = read.csv("Advertising.csv", stringsAsFactors = T)
ad = ad[-c(6, 131), ]
ad$TV2 = ad$TV^2
ad$R2 = ad$radio^2
ad$N2 = ad$newspaper^2
adFit = lm(sales ~ ., data=ad)
plot(adFit, col="blue", pch=20) 
# -> Q-Q plot much better. Heteroskedasticity still strong.
# Residual plot worse than (iii)
# Perhaps we need Quadratic + Interactions.
# Let's throw everything in!
adFit = lm(sales ~ .^2, data=ad) # include all interactions
plot(adFit, col="blue", pch=20) 
# -> Much better all around.

############################################
# 9. Linearity/ Log-log model
############################################
# imports data
par(mfrow=c(1,2))
par(mar=rep(2, 4))
trade = read.csv("imports.csv")
attach(trade)
plot(IMPORTS, GDP, col=0, xlim=c(0,1300))
text(IMPORTS, GDP, labels=Country)
plot(log(IMPORTS), log(GDP), col=0, xlim=c(-2.5, 9))
text(log(IMPORTS), log(GDP), labels=Country)
#
# Superarket data
attach(confood <- read.csv("confood.csv"))
par(mfrow=c(1,2))
plot(Price,Sales, pch=20)
plot(log(Price),log(Sales), pch=20)
par(mfrow=c(1, 1))

# Natural scale
fit = lm(Sales ~ Price)
summary(fit) # Looks ok but...
par(mfrow=c(2, 2))
plot(fit, pch=20, col="blue", cex=1.5)

con <- lm(log(Sales) ~ log(Price))
summary(con)
coef(con)
plot(log(Price), log(Sales), pch=20)
abline(con, col="blue")

plot(con, pch=20, col="blue", cex=1.5)

############################################
# 10. Multicolinearity
############################################
rm(list=ls())
par(mfrow=c(1, 1))
ad = read.csv("Advertising.csv")
adFit = lm(sales ~., data=ad)
summary(adFit)
# -> newspaper is not significant
adFit = lm(sales ~ newspaper, data=ad)
summary(adFit)
#
cor(ad)
# -> newspaper is now significant!
# Here is a bad case.
# ad$internet = ad$radio + rnorm(nrow(ad), sd=0.1)
# adFit = lm(sales ~ TV + newspaper + radio + internet, data=ad)
# -> Now radio is not significant. But radio/internet are significant if alone.
adFit = lm(sales ~., data=ad)
vif(adFit)  # checks multicolinearity. Values larger than 3-5 indicate potentially high multicollinearity

# Multicollinearity inflates standard errors. Here is a simulation.
set.seed(41100)
x1 = rnorm(1000)
x2 = x1 + rnorm(1000, sd=0.01)

y = x1 + x2 + rnorm(1000, sd=1)# y = x1+x2
fit = lm(y ~ x1 + x2)
summary(fit) # No significance

vif(fit) # Very high multicollinearity
plot(x1, x2) # see for yourself!

# World of careful statistician
fit = lm(y ~ x1)  # drop one variable
summary(fit) # x1 highly significant

x = x1 + x2  # create new variable
fit = lm(y ~ x)
summary(fit) # highly significant as well. 

# x1,x2 are both individually significant. We just can't separate them.

# ... or do PCA (not included this year)
X = as.matrix(data.frame(x1=x1, x2=x2))
pca = prcomp(X)
pca
PC = X %*% pca$rotation
fit = lm(y ~ PC)
summary(fit)


ibrary(ggplot2)

# Load the iris dataset
data(iris)

# Perform PCA, excluding the Species column
pca_result <- prcomp(iris[, 1:4], scale. = TRUE)

# Create a data frame with the PCA results
pca_df <- data.frame(PC1 = pca_result$x[,1], PC2 = pca_result$x[,2], Species = iris$Species)

# Plot the PCA results using ggplot2
ggplot(pca_df, aes(x = PC1, y = PC2, color = Species)) +
  geom_point(size = 3) +
  labs(title = "PCA on Iris Dataset", x = "Principal Component 1", y = "Principal Component 2") +
  theme_minimal()

# Principal components with advertising data.
#
rm(list=ls())
par(mfrow=c(2, 2))
ad = read.csv("Advertising.csv")


# persp3D(z = z, x = x, y = y)
# NewsCol = factor(cut(ad$newspaper, breaks = 5))
plot(ad$TV, ad$radio, cex=0.15*ad$sales, pch=20)
plot(ad$TV, ad$newspaper, cex=0.15*ad$sales, pch=20)
plot(ad$radio, ad$newspaper, cex=0.15*ad$sales, pch=20)

# What if I wanted to invest in a "campaign"?
X = as.matrix(ad[, -4])  # remove the Sales column
head(X)
pca = prcomp(X)
pca 

PC = X %*% pca$rotation    # the principal components
# Every PC column is a linear combination of TV, Radio, Newspaper.
# Can all be interpreted?
print(round(cor(PC), 6))
par(mfrow=c(1, 1))
biplot(pca, cex=c(0.6, 1.3), xlim=c(-0.12, 0.12))
fit = lm(ad$sales  ~ X)
summary(fit)

fit2 = lm(ad$sales ~ PC)
summary(fit2)

# Customer segmentation
customer = read.csv("customer_data.csv")
# Sex: (0 male, 1 female)
# Marital status: (0 single, 1 non-single {divorced/seperated/married/widowed})
# Education: (0 other/unknown, 1 High school, 2 university, 3 graduate school)
# Occupation: (1 unemployed/unskilled, 1 skilled employee/official, 2 management/staf-employed/highly qualified employee/officerdim(customer)
# Settlement size: (0 small city, 1 mid-size city, 2 big city
# https://github.com/gamagilang/customeranalytics/blob/main/customer_analytics.ipynb
X = as.matrix(customer[, -1])  # remove ID
head(X)

# Segmentation
set.seed(41100)
clusters = kmeans(X, centers = 4)  # Assume 3 clusters for this example
df = data.frame(X, cluster=clusters$cluster)
cols = setdiff(colnames(df), "cluster")
df %>% group_by(cluster) %>% summarize(across(all_of(cols), ~mean(.x))) 

# Let's name the clusters. 
# https://assets.cengage.com/gale/docs/training/GCT19641369%20AOD%20Demographics%20at%20a%20Glance.pdf
# https://appliedgeographic.com/AGS_2010%20web%20pdf%20files/Mosaic%20Global%20E-Handbook.pdf
#
# 1=SOPHISTICATED SINGLES, urban, high income males, middle-age high employed, single
# 2=RURAL INHERITCANCE, rural, low income, low employment, single/married, younger
# 3=WIRED FOR SUCCESS, more urban, higher income/employment than 2.
# 4=YOUNG CITY SOLOS, urban, high income, high employed, single, moving toward 1
cluster.names = c("SOPHISTICATED SINGLES", "RURAL INHERITCANCE", "WIRED FOR SUCCESS",
                  "YOUNG CITY SOLOS")

df$cluster_name = cluster.names[df$cluster]
# first two principal components
pca = prcomp(X)
PC = X %*% pca$rotation    # the principal components
pca_df = data.frame(PC1=PC[,1], PC2=PC[,2])
pca_df$cluster = as.factor(df$cluster_name)

par(mar=rep(5, 4))
ggplot(pca_df, aes(x = PC1, y = PC2, color = cluster)) +
  geom_point(size = 3) +
  labs(title = "Customer Segmentation Using PCA and K-means", x = "Principal Component 1", y = "Principal Component 2") +
  theme_minimal() +
  scale_color_manual(values = c("red", "green", "blue", "purple"))


# Clustered errors.
par(mfrow=c(1, 1))
rm(list=ls())
set.seed(41100)
n = 100 # total observations
n1 = 0.90*n # no.obs in cluster 1
n2 = 0.10*n # no.obs in cluster 2
id = c(rep(1, n1), rep(2, n2))  # cluster ids
x = runif(n) + 1*(id==2) # X values

clust1_effect = rnorm(1) # cluster 1 effect
clust2_effect = rnorm(1)  # cluster 1 effect
eps_clust1 = rep(clust1_effect, n1) + 0.1*rnorm(n1) # errors in cluster 1 (correlated)
eps_clust2 = rep(clust2_effect, n2) + 0.1*rnorm(n2) # errors in cluster 2 (independent)

eps = c(eps_clust1, eps_clust2) # total errors
y = -1 + 0*x + eps # regression model -- no avg relationship between Y,X
reg = lm(y ~ x)
summary(reg) # OLS finds strong effects.
plot(x, y, pch=20, col=id,cex=1.5)
library(sandwich)
sqrt(vcovCL(reg, cluster=id)[2,2]) # clustered standard errors
# Clustered se = 0.225  >> 0.037 from OLS. 
# The t-value based on clustered se is 0.20288/0.225= 0.902 (not significant.)
# OLS mistakenly assumes that all data are iid, that's why it is so confident about the result.
# However, in this case there is strong correlation between datapoints.
# "Effective sample" is much smaller than 100.

## Trade data.
trade = read.csv("trade.csv")
head(trade)

fit = lm(lvalue ~ cu + ldist + lrgdpcc + lrgdp + regional + comlang + border, data=trade)
summary(fit)

library(sandwich)
library(lmtest)

# Compute robust standard errors with doubly clustered errors
robust_se <- coeftest(fit, vcov = sandwich, cluster = c("ccode1", "ccode2"))

robust_se

# Extract the t-statistic and p-value for the "cu" coefficient
cu_coefficient_test <- robust_se["cu", c("t-statistic", "Pr(>|t|)")]

# Print the results
print(cu_coefficient_test)

par(mfrow=c(2, 2))
plot(fit, pch=20, col="blue")
