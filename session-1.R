rm(list=ls())
#' The Iris dataset is a well-known dataset in data analysis and machine learning, featuring 150 records of iris 
#' flowers with four characteristics (sepal length, sepal width, petal length, and petal width) and labels for 
#' three species (Setosa, Versicolor, and Virginica). 
#' 
#' It's widely used as a simple, accessible tool to introduce classification algorithms, serving as a benchmark 
#' for comparing models and understanding key concepts like pattern recognition due to its clear distinctions
#'  between species and balanced, labeled data.
#'  
#'  https://k3-production-bucket.s3.amazonaws.com/uploads/cD6ccKKMJJW8rENfe_51518iris%20img1.png

# R installation, other help (e.g., Google Colab)

# histogram
head(iris)
par(mfrow=c(2, 2)) # 2x2 grid
hist(iris$Sepal.Length)
hist(iris$Sepal.Width)
hist(iris$Petal.Length)
hist(iris$Petal.Width) # holes in a histogram indicate different species

#' Confirm with colored histogram. Ask GPT to generate histogram colored by species.
#'  Prompt: make a histogram of petal width in the iris dataset and color by species. 
library(ggplot2)
ggplot(iris, aes(x = Petal.Width, fill = Species)) +
  geom_histogram(position = "identity",
                 alpha = 0.6,
                 bins = 20) +
  labs(title = "Histogram of Petal Width by Species",
       x = "Petal Width",
       y = "Count") +
  theme_minimal()

# 2. Boxplot + Predictive power.
# Is species predictive of petal length in iris flower?
par(mfrow=c(1, 1))
boxplot(Petal.Length ~ Species, data=iris)
# Do we see a pattern? Yes! Highly predictive.

# Is sepal width predictive of petal length?
boxplot(Petal.Length ~ cut(Petal.Width,5), data=iris)
boxplot(Sepal.Length ~ cut(Sepal.Width,5), data=iris)
# Petal width is highly predictive for petal length. 
# But sepal width is not predictive of sepal length.

# Is this result robust? Yes, according to GPT:
#' Petals and sepals play different biological roles. Petals are tightly linked in function: 
#' they work together to attract pollinators. As a result, petal length and petal width scale together. 
#' Sepals serve a different role: they protect the flower bud before blooming. 
#' Their length and width vary more independently across species and environments.

#' Data wrangling with Covid data (mirrors HW question)
#'  Goal: Data preprocessing, data cleaning in the real world. 
#'  Model: Vaccination rates ~ median_age summarized by location.
rm(list=ls())
library(tidyverse)  # install.packages("tidyverse")
coronavirus = read.csv("owid-covid-data.csv")
nrow(coronavirus) # 118k observations
dim(coronavirus)
head(coronavirus) # large dataset! We need to do some cleaning.

df = coronavirus %>% select(location, people_vaccinated_per_hundred, median_age) # Select only (location, #vaccinated, age)
df = df %>% na.omit # Remove NAs.
head(df) # much cleaner! 

df = df %>% group_by(location) %>% summarise(vacc_rate=max(people_vaccinated_per_hundred, na.rm=T), 
                                             median_age=mean(median_age))

head(df) # summarize vaccination rates and age per country
dim(df) # more compact and cleaner than the original dataset

plot(vacc_rate ~  median_age, data=df, pch=20, cex=1)  # vacc_rate > 100

# what is the top-right country?
text(x=df$median_age, y=df$vacc_rate+2, labels = df$location, col="blue", cex=0.5)
# This adds text specified in "labels"  at the locations specified in vectors "x" and "y".
# Portugal.

# Color with red countries with low vacc rate (e.g., < 50%) and higher median age (e.g., > 35)
is_risk = (df$vacc_rate < 50) * (df$median_age > 35)
plot(vacc_rate ~  median_age, data=df, pch=20, cex=1)  # vacc_rate > 100
text(x=df$median_age, y=df$vacc_rate+2, df$location, cex=0.6, col=is_risk+1)

# Optimality and OLS  (mirros HW problem)
rm(list=ls())
size = c(.8,.9,1,1.1,1.4,1.4,1.5,1.6,1.8,2,2.4,2.5,2.7,3.2,3.5)
price = c(70,83,74,93,89,58,85,114, 95,100,138,111,124,161,172)

# Loss function: Given par = c(b0, b1). Given b0,b1 calculates the sum(residuals^2)
loss_fn = function(par) {
  b0 = par[1] # Unpack the input and map to parameters (intercept and slope)
  b1 = par[2]
  y_hat = b0 + b1 * size # predict Y given the parameter values
  e = (price - y_hat) # calculate residuals
  loss = sum(e^2) # loss = sum of squared residuals
  return(loss) # return the loss value
}

# loss_fn is a function in R. "par" is the input, and it is supposed to 
# be a 2-element vector, where the first is the intercept and the second is the slope.
# e.g., 
loss_fn(c(10, 10)) # total loss of model price = 10 + 10*size
loss_fn(c(-10, 10)) # total loss of model price = -10 + 10*size

loss_fn( coef(lm(price ~ size)) ) # You can't beat that!

# Least squares using optim() function (HW optional problem)
optim(par=c(0,0), fn=loss_fn) # $par has the best configuration according to optim()
# compare to  coef(lm(price ~ size)
coef(lm(price ~ size))
