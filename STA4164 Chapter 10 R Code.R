#Attach the "Auto" dataset from the ISLR package.
library(ISLR)
attach(Auto)
head(Auto)

#Simple correlation: cor(X,Y)
cor(horsepower, mpg)

#Correlation Matrix: cor(df)
#NOTE: all predcictors must be numeric or else this function
#won't work.


#In the Miami dataset, the last predictor in the name of the 
#car, so the function will throw an error:
cor(Auto)

#To remedy this, either exclude non-numeric columns
#or only include numeric ones
cor(Auto[,-c(9)]) #Excludes column 9
cor(Auto[,c(1:8)]) #Includes columns 1-8

#For partial correlation, install the "ppcor" library
#to use the "pcor" function
library(ppcor)
pcor(Auto[,-c(9)])

