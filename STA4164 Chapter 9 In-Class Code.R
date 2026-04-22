#ISLR Library
library(ISLR)

attach(Auto)
?Auto

#Print out dataset
print(Auto)
head(Auto) #prints out first 6 lines

#Scatterplots
plot(horsepower, mpg) #Try hp^(-1)
plot(weight, mpg) #Try weight^(-1)
plot(acceleration, mpg) #Try no transformation

pairs(Auto) #Print scatterplot matrix of all vars
pairs(Auto[ ,c(1,4,5,6)])

###############################
#model <- lm(y ~ x1 + x2 + x3 + I(x1^2), data=dataset)
full_model <- lm(mpg ~ horsepower + weight + acceleration
                 + I(horsepower^-1) + I(weight^-1),
                 data=Auto)
options(digits=4, scipen=4)
summary(full_model)

#Multiple Partial F-Test
#Test for inverse terms to see if they are needed.
anova(full_model)

#Build model without terms being tested.
reduced_model <- lm(mpg ~ horsepower + weight + acceleration,
                    data=Auto)
#Run partial F-Test comparing full model to reduced model.
anova(reduced_model, full_model)

###########################################################
model <- lm(mpg ~ horsepower, data=Auto)
summary(model)

###########################################################
#Center
df <- Auto
#Center horsepower
print(df$horsepower)
mean(df$horsepower)
sd(df$horsepower)
#Centering
df$horsepower <- (df$horsepower - mean(df$horsepower))
#Showing that mean = 0
print(df$horsepower)
mean(df$horsepower)
sd(df$horsepower)
######################################
#Standardize a variable
print(df$weight)
mean(df$weight)
sd(df$weight)

#Standardization
df$weight <- (df$weight - mean(df$weight))/sd(df$weight)
print(df$weight)
mean(df$weight)
sd(df$weight)

###################################################
attach(College)
?College

pairs(College[,c("Grad.Rate", "perc.alumni", "Top10perc",
                 "Outstate")])

full_model <- lm(Grad.Rate ~ perc.alumni + Outstate + Top10perc
                 + I(log(Top10perc)), data=College)
summary(full_model)

reduced_model <- lm(Grad.Rate ~ perc.alumni + Outstate, data=College)
anova(reduced_model, full_model)

basic_model <- lm(Grad.Rate ~ perc.alumni + Outstate + Top10perc,
                  data=College)
summary(basic_model)




