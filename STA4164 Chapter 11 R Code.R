attach(mtcars)
head(mtcars)
#Suppose we want to look Y = mpg vs. X1 = horsepower (hp),
#X2 = weight (wt), and X3 = 1/4 mile time (qsec)

#To make an interaction term, you can either use
#X1:X2, or
#X1*X2

#Suppose we want X1, X2, X3, and the two-way interactions with
#X1 and the other variables

model1 <- lm(mpg ~ hp + wt + qsec + hp:wt + hp:qsec, data=mtcars)
summary(model1)

#If we wanted to test the interaction terms collectively, we could
#build a model without the terms and test them
#uhhh, i gues swe're looking for insignificance to proceed?
#okay, review confounding.  has to change by 10%

model2 <- lm(mpg ~ hp + wt + qsec, data=mtcars)
summary(model2)

anova(model2, model1)

#Some other fun R stuff:
#If you just use X1*X2, it will do the interaction and the main effects
#If you use X1:X2, it will just do the interaction term and no main effects

#For example, if you want hp, wt, and their interaction:
model3 <- lm(mpg ~ hp*wt, data=mtcars)
summary(model3)

model4 <- lm(mpg ~ hp:wt, data=mtcars)
summary(model4)

##########################
#Confounding

#Suppose we want to look at qsec time vs. miles per gallon,
#but we want to adjust for weight as a potential confounder.

#Step 1: Test the interaction
modelA <- lm(mpg ~ wt+qsec+wt:qsec, data=mtcars)
summary(modelA)

#Step 2: Build 
modelB <- lm(mpg ~ wt+qsec, data=mtcars)
summary(modelB)
modelC <- lm(mpg ~ qsec, data=mtcars)
summary(modelC)

#We can see the coefficient changes from 1.4121 to 0.9292, which
#is more than a 10% change.

