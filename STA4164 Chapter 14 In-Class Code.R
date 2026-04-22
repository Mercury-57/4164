library(MASS)
library(car)
library(olsrr)

#For dataset (graduation rates):
library(ISLR)

df <- data.frame(College)
attach(df)
head(df)

#General Summary Stats
summary(df)
dim(df)
#Remove all values where grad.rate > 100.
df <- df[df$Grad.Rate <= 100, ] 

#df <- df[-c(5,7,8),] #Remove Row 5, 7 and 8

#Boxplots and Histograms
boxplot(Grad.Rate)
boxplot(Grad.Rate, horizontal = T, xlab = "Graduation Rate (%)",
        main = "Distribution of Graduation Rates")

hist(Grad.Rate)

#Partial Regression Plots
#car library
model1 <- lm(Grad.Rate ~ ., data=df)
crPlots(model1)

model2 <- lm(Grad.Rate ~ . + I(log(Expend)), data=df)
crPlots(model2)

#Shapiro-Wilk Test
shapiro.test(model1$residuals)

boxCox(model1)

#Metrics
#Leverage
tail(sort(hatvalues(model1)), n=20)

#Jackknife Residuals
tail(sort(studres(model1)), 20)
head(sort(studres(model1)), 20)

qt(.975, 776-17-2)

#Cook's Distance
tail(sort(cooks.distance(model1)), 25)

#VIF OLSRR library
ols_coll_diag(model1)
options(scipen=8)
