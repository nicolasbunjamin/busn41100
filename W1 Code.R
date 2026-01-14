##########################################################################
##	Class: BUS 41100 Applied Regression Analysis
##	Week 1
##	Panos Toulis
##
##	Data files:
##		-Ames_house41100.csv Housing prices in Ames, Iowa.
##       Description https://www.kaggle.com/c/house-prices-advanced-regression-techniques/data        
##    -imdb_small.csv
##    - owid-covid.data.csv 
##        See https://ourworldindata.org/coronavirus-source-data
##########################################################################
rm(list=ls())
options(digits=4)
# Load house price data
house = read.csv("Ames_house41100.csv", stringsAsFactors = T)
head(house)
View(house)


# Histograms
par(mfrow=c(1, 3))
hist(house$YearBuilt)
hist(house$TotalSF)
hist(house$Price)

# or attach(house)... then hist(YearBuilt) - This adds all variables in the working environment.

# Boxplot
par(mfrow=c(1, 1))
boxplot(Price ~ (YearBuilt > 2000), data=house)

# Scatterplot
par(mfrow=c(1, 2))
plot(Price ~ YearBuilt, data=house, pch=20)
plot(Price ~ TotalSF, data=house, pch=20, cex=1)

par(mfrow=c(1, 1))
isNew = (house$YearBuilt > 2000) # 'IsNew' is an engineered feature 
plot(Price ~ TotalSF, data=house, col=1+isNew, pch=20, cex=0.75)


## Using ChatGPT:
# install.packages("ggplot2")
library(ggplot2)
data = read.csv("Ames_house41100.csv")
# Create a scatterplot with ggplot2
ggplot(data, aes(x = TotalSF, y = Price, color = YearBuilt > 2000)) +
  geom_point() +
  scale_color_manual(values = c("red", "blue"), labels = c("Before 2000", "After 2000")) +
  labs(x = "Total Square Feet (TotalSF)", y = "Price") +
  theme_minimal()

## Conditional distributions (use artificial data)
par(mfrow=c(1,1))
## artificial house price data
x <- runif(200, 0.5, 3.5)
e <- rnorm(200, 0, 50)
y <- 120 + 75*x + e
plot(x, y, xlab="size", ylab="price")
abline(120, 75, lwd=2)
v <- c(1, 1.5, 2, 2.5, 3, 3.5)
abline(v=v, col="green", lty=2)

bins <- list()
bins$marg <- y[y >= 1]
bins[["0-1"]] <- y[x >= 0 & x < 1]

bins[["1-1.5"]] <- y[x >= 1 & x < 1.5]
bins[["1.5-2"]] <- y[x >= 1.5 & x < 2]
bins[["2-2.5"]] <- y[x >= 2 & x < 2.5]
bins[["2.5-3"]] <- y[x >= 2.5 & x < 3]
bins[["3-3.5"]] <- y[x >= 3 & x < 3.5]
boxplot(bins, col="green", ylab="price")
lines(c(2, 6), 120+75*c(1.25,3.25), lwd=2)

# On original data
house = read.csv("Ames_house41100.csv")

house = house %>% mutate(Category=cut(TotalSF/1000, breaks=5))
par(mfrow=c(1,2))
boxplot(house$Price) # marginal
boxplot(Price ~ Category, house) # conditional


# Correlations.
library("mvtnorm") # Visualize correlations
par(mfrow=c(2,2), mai=c(.5,.5,.1,.1))
plot(rmvnorm(200,rep(0,2), matrix(c(1,1,1,1), ncol=2)), pch=20, xlab="", ylab="",
     xlim=c(-3,3), ylim=c(-3,3))
text(x=-2, y=2.5, "corr = 1", col=2, cex=1.3)
plot(rmvnorm(200,rep(0,2), matrix(c(1,.5,.5,1), ncol=2)), pch=20, xlab="", ylab="",
     xlim=c(-3,3), ylim=c(-3,3))
text(x=-2, y=2.5, "corr = .5", col=2, cex=1.3)
plot(rmvnorm(200,rep(0,2), matrix(c(1,.8,.8,1), ncol=2)), pch=20, xlab="", ylab="",
     xlim=c(-3,3), ylim=c(-3,3))
text(x=-2, y=2.5, "corr = .8", col=2, cex=1.3)
plot(rmvnorm(200,rep(0,2), matrix(c(1,-.8,-.8,1), ncol=2)), pch=20, xlab="", ylab="",
     xlim=c(-3,3), ylim=c(-3,3))
text(x=2, y=2.5, "corr = -.8", col=2, cex=1.3)

par(mfrow=c(1,2))
x = rnorm(200)
y = -x^2 + rnorm(200,0,.2)
z = cbind(x,y)
plot(z, pch=20, xlab="", ylab="", main=paste("corr =", round(cor(z[,1], z[,2]),2)))

z = rbind(rmvnorm(199,c(0,0)), c(20,20))
plot(z, pch=20, xlab="", ylab="", main=paste("corr =", round(cor(z[,1], z[,2]),2)))


## Some subset of house price data: just price (in $100,000) vs size (in 1000 sq.ft.)
par(mfrow=c(1, 1))
par(mar=rep(4, 4))
size <- c(.8,.9,1,1.1,1.4,1.4,1.5,1.6,1.8,2,2.4,2.5,2.7,3.2,3.5)
price <- c(70,83,74,93,89,58,85,114,95,100,138,111,124,161,172)

plot(size, price, pch=20, cex=3, xlim=c(0, 4), ylim=c(0, 200))

b1_eyeball = 40 # approximately ~ diff(range(price)) /diff(range(size))  # Δprice/ Δsize
b0_eyeball = 30 # roughly where eyeball line hits price axis

# Eyeball lines
plot(size, price, pch=20, cex=3, xlim=c(0, 4), ylim=c(0, 200))## repeated from above
abline(b0_eyeball, b1_eyeball, col="red", lwd=2) ## eyeball method (abline takes the slope and intercept)
abline(50, 25, col="blue")
legend("bottomright", c("eyeball 1", "eyeball2"),  col=c("red", "blue"), lty=1)

## Brute force solution.
all_b = expand.grid(b0=seq(-100, 100, length.out=2000),
                    b1=seq(-100, 100, length.out=2000))
loss_fn = function(par) {
  b0 = par[1]
  b1 = par[2]
  y_hat = b0 + b1 * size
  loss = sum((price - y_hat)^2)
  return(loss)
}
all_loss = apply(all_b, 1, loss_fn)
idx = which.min(all_loss)
all_b[idx,]

# least squares regression
reg <- lm(price ~ size) 
reg
abline(reg, col="green")
legend("bottomright", c("eyeball", "LS"), col=c("red", "green"), lty=1)

plot(size, reg$fitted, pch=20, xlab="X", 
	ylab="Fitted Values")
text(x=3, y=80, col=2, cex=1.5,
	paste("corr(y.hat, x) =", cor(size, reg$fitted)))

# Residuals
plot(size, reg$fitted-price, pch=20, xlab="X", 
	ylab="Residuals")
text(x=3.1, y=26, col=2, cex=1.5,
	paste("corr(e, x) =", round(cor(size, reg$fitted-price),2)))
text(x=3.1, y=19, col=4, cex=1.5,
     paste("mean(e) =", round(mean(reg$fitted-price),0)))
abline(h=0, col=8, lty=2)

# OLS vs "Weird Line"
b0 = reg$coefficients[1]; b1 = reg$coefficients[2]
plot(size, price, pch=20, xlab="X", ylab="Y")
abline(reg, col="blue")
abline(50, 25, col="red")
text(x=2, y=150, col=4, 
	paste("LS line:", round(b0,1), "+", round(b1,1), "X"), cex=2)
text(x=2.5, y=90, "Weird line: 10 + 50 X", col=2, cex=2)

weird_resid <- price - (50 + 25*size)
plot(size, weird_resid, pch=20, xlab="X", ylab="Weird Residuals")
text(x=3, y=20, paste("corr(e, x) =",
            round(cor(size, weird_resid),1)), col=2, cex=1.5)
text(x=3, y=13, paste("mean(e) =",
            round(mean(weird_resid),1)), col=4, cex=1.5)
lines(size, lm(weird_resid ~ size)$fitted.values, col=2)
abline(h=0, col=8, lty=2)


# Least squares for Ames house data.
house = read.csv("Ames_house41100.csv")
Y = house$Price
X = house$TotalSF

fit = lm(Y ~ X)
fit

# IMDB data
rm(list=ls())
D = read.csv("imdb_small.csv")
Y = D$gross; X = D$budget
plot(X, Y, pch=20)

reg = lm(Y ~ X)
abline(reg, col="blue")

print(reg)  # See the coefficients
plot(X, reg$residuals, pch=20) # plot residuals
abline(h=0, lty=3)


# Covid-19 data (optional)
rm(list=ls())
coronavirus = read.csv("owid-covid-data.csv")
colnames(coronavirus)
# grab relevant data
coronavirus = coronavirus %>%
  select(location, human_development_index, total_cases, total_deaths)

coronavirus = coronavirus %>% na.omit # remove NA entries

# transform to get mortality rate.
df = coronavirus %>% group_by(location) %>%
  summarise(hdi=100*max(human_development_index),
            mortality_rate=100*max(total_deaths) / max(total_cases))

lm(mortality_rate ~ hdi, data=df)

# With AI. Prompt:
#' Load the data frame in file "owid-covid-data.csv" and name it "coronavirus". 
#' In this data frame, for every country in "location" column calculate the maximum  of column "human_development_index" 
#'  and the mortality rate  as the ratio of max "total_deaths" over max "total_cases". 
#'    
#' Output from GPT:
#' 
# Load the data from the CSV file into a data frame named "coronavirus"
coronavirus <- read.csv("owid-covid-data.csv", header = TRUE)

# Assuming you have the dplyr package installed
library(dplyr)

# Calculate the maximum human development index and mortality rate by country
result <- coronavirus %>%
  filter(!is.na(human_development_index)) %>% # Exclude rows with missing HDI
  group_by(location) %>%
  summarise(
    max_hdi = max(human_development_index),
    max_mortality_rate = max(total_deaths, na.rm = TRUE) / max(total_cases, na.rm = TRUE)
  )

# Run a least squares regression of HDI with respect to mortality rate
lm_model <- lm(max_hdi ~ mortality_rate, data = result)

# Print the regression summary
summary(lm_model)

