#' BUS 41100 Applied Regression
#' HW1 -- Panos Toulis (panos.toulis@chicagobooth.edu)
#' These are suggested solutions. In general, we may accept many different 
#' ways to solve a problem as long as the argument is reasonable and consistent.

rm(list=ls()) # cleans up the workspace.

# Q1
# load data
data = read.csv("scatterplots.csv")
# create a 2x2 grid to place plots.
par(mfrow=c(2, 2))
# at every iteration extract X and Y
for(i in c(1, 3, 5, 7)) { 
  # this will make i take values 1, 3, 5, 7 iteratively
  # and will repeat code in braces for every value of i.
  Y = data[, i]
  X = data[, i+1]
  plot(X, Y, main=sprintf("pair %d -- correlation = %.2f", i, cor(Y, X)), pch=20, cex=1.2)
}
#' Note: Correlation uncovers only linear relationships. 
#' Two pairs of X, Y could have the same correlation but their relationship could look very different!

# Q2 - House Prices
#' (a)(i) Recall the example from class. High correlation could be solely due to one outlier point.
#'    (ii) A large mansion that is very expensive could drive the correlation unusually high.
#'    
#' (b)(i) According to the model, 75$ is the value of sq foot. ("one increase in sq ft leads to $75 increase in price, on average)
#'        $180 constant premium.
#'  (ii)  180 + 2*75 = 330. Price is $330,000
#'  
#'  (c)(i) Residual = actual - predicted = 290 - 260 = $30,000.
#'  (ii) It under-predicted.
#'  (iii) Because they quantify how far away the model predictions are from the truth.
#'  
#'  (d)(i) It is not optimal in the least squares sense. (Not the OLS solution)
#'  (ii) The OLS solution produces residuals that are uncorrelated with covariates (TotalSF)
#'  
#' Q3 - IMDB
#' 
rm(list=ls())
imdb = read.csv("imdb_small.csv")
# (a)
fit = lm(gross ~ actor_1_facebook_likes, imdb)
fit
# (b) 1000 likes is 'worth' $2619 

#  (c) 20000*2619 = 52mil. This number is definitely inflated. Perhaps due to small sample size (e.g. 
#. from scatterplot gross ~ actor_1_like , it looks like we only have data from movies with popular actors that were successfull, but don't have 
#. data on movies with popular actors that failed.

#' Q4 - Covid data
rm(list=ls())
library(tidyverse)
covid = read.csv("owid-covid-data.csv", stringsAsFactors = T)
table(covid$location)  
#' (a) includes 586 instances of "Africa".

library(countries)
covid = covid %>% filter(location %in% list_countries())
#' (b) at least location does not refer to a continent now.

#' Execture
covid = covid %>% select(location, total_cases, total_deaths) %>% na.omit
covid = covid %>% group_by(location) %>% 
  summarise(mortality_rate=100*max(total_deaths) / max(total_cases)) %>% arrange(mortality_rate)

plot(covid$mortality_rate, pch=20)
#' (c) Country is Vanuatu, a gorgeous archipelago in the Pacific. Let's investigate.
#' Count deaths/cases in Vanuatu.
coronavirus %>% filter(location=="Vanuatu") %>% summarize(cases=max(total_cases), 
                                                          deaths=max(total_deaths))
#' Turns out there were only 4 cases and 1 death = 25% mortality!
#' The other country is Yemen. Let's remove both and run analysis again.


#' Q5 - Optimality of OLS
rm(list=ls())
size = c(.8,.9,1,1.1,1.4,1.4,1.5,1.6,1.8,2,2.4,2.5,2.7,3.2,3.5)
price = c(70,83,74,93,89,58,85,114, 95,100,138,111,124,161,172)

# (a) 
ols = lm(price ~ size) # intercept =38.88, slope=35.
e = ols$fitted.values - price
cor(e, size) # almost 0

# (b) loss function. param = c(intercept, slope) vector with two elements.
loss = function(param) {
  price_pred = param[1]+param[2]*size
  e = price_pred - price # residual
  sum(e^2) # sum of squared residuals
}

loss(coef(ols))

# (c) my eyeball Y^ = 35 + 40*size
loss(c(35, 40))


# (d) 
all_b =  expand.grid(b0=seq(-50, 50, length.out=200),
                     b1=seq(-50, 50, length.out=200))
# Total combinations = 200 * 200 = 40000

# (e)
all_loss = apply(all_b, 1, loss)
all(all_loss >= loss(coef(ols))) # indeed!

# Install if needed
library(ggplot2)

ols_coef = coef(ols)
ggplot(all_b, aes(b0, b1, fill = all_loss)) +
  geom_tile() +
  scale_fill_viridis_c() +
  geom_point(aes(x = ols_coef[1], y = ols_coef[2]),
             color = "red", size = 2) +
  labs(title = "Loss Surface (Sum of Squared Errors)",
       x = "Intercept (b0)",
       y = "Slope (b1)") +
  theme_minimal()

# optional 
out = optim(par=c(0,0), fn=loss) # optimizes loss() directly. 
print(paste("optim() OLS solution = ", paste(round(out$par,2), collapse=",")))
print(paste("lm() OLS solution = ", paste(round(coef(ols),2), collapse=",")))
# Very close! 
 