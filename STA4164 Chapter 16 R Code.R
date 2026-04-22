#ISLR library to find datasets
library(ISLR)

#olsrr library for functions we need
library(olsrr)

############## Credit Dataset ####################
#Credit dataset, looking at all possible models
attach(Credit)
head(Credit)
set.seed(12)

#Creating a new variable called Debt to demonstrate
#what happens with a collinear predictor.  
df <- Credit
df$Debt <- df$Balance + rnorm(400, 200, 20)

full_model <- lm(Rating ~ Income + Balance + Cards + Debt,
                 data=df)
summary(full_model)

criterion <- ols_step_all_possible(full_model)
criterion$result[,c(2,3,4,5,8,9,11)]

#Forward Selection, p-value
ols_step_forward_p(full_model, p_val = 0.1)
#Backward Selection, p-value
ols_step_backward_p(full_model, p_val = 0.1)
#Stepwise Selection, p-value
ols_step_both_p(full_model, p_enter = 0.10, p_remove = 0.10)


############### Credit Dataset Manually #################
#This is fitting all models
#Don't do this in practice, use algorithms
#Rating ~ Income + Balance + Cards + Debt
modelA1 <- lm(Rating ~ Income, data=df)
modelA2 <- lm(Rating ~ Balance, data=df)
modelA3 <- lm(Rating ~ Cards, data=df)
modelA4 <- lm(Rating ~ Debt, data=df)

modelB1 <- lm(Rating ~ Income + Balance, data=df)
modelB2 <- lm(Rating ~ Income + Cards, data=df)
modelB3 <- lm(Rating ~ Income + Debt, data=df)
modelB4 <- lm(Rating ~ Balance + Cards, data=df)
modelB5 <- lm(Rating ~ Balance + Debt, data=df)
modelB6 <- lm(Rating ~ Cards + Debt, data=df)

modelC1 <- lm(Rating ~ Income + Balance + Cards, data=df)
modelC2 <- lm(Rating ~ Income + Balance + Debt, data=df)
modelC3 <- lm(Rating ~ Income + Cards + Debt, data=df)
modelC4 <- lm(Rating ~ Balance + Cards + Debt, data=df)

modelD <- lm(Rating ~ Income + Balance + Cards + Debt,
             data=df)
options(scipen = 5)
summary(modelA1)
summary(modelA2)
summary(modelA3)
summary(modelA4)
summary(modelB1)
summary(modelB2)
summary(modelB3)
summary(modelB4)
summary(modelB5)
summary(modelB6)
summary(modelC1)
summary(modelC2)
summary(modelC3)
summary(modelC4)
summary(modelD)

ols_aic(modelA1)
ols_aic(modelA2)
ols_aic(modelA3)
ols_aic(modelA4)
ols_aic(modelB1)
ols_aic(modelB2)
ols_aic(modelB3)
ols_aic(modelB4)
ols_aic(modelB5)
ols_aic(modelB6)
ols_aic(modelC1)
ols_aic(modelC2)
ols_aic(modelC3)
ols_aic(modelC4)
ols_aic(modelD)

#Use modelB1 for metrics
library(Metrics)
mse(df$Rating, modelB1$fitted.values)
mae(df$Rating, modelB1$fitted.values)


############### Graduation Rate Data set ######################
#Remove all impossible values
df2 <- College[College$Grad.Rate <= 100,]
df3 <- df2[df2$PhD <= 100,]
dim(df3)

#Use the "rsample" library
library(rsample)

set.seed(1) #Set seed to ensure results can be replicated
data_split <- initial_split(df3, prop=0.50)

df3_train <- training(data_split)
df3_test <- testing(data_split)

dim(df3_train)
dim(df3_test)

#Build the full model, including transformations and 
#interactions you previously researched.

college_model <- lm(Grad.Rate ~ ., data=df3_train)
summary(college_model) #Overall F-Test
 
#Since at least one term is needed (p-value < .05), proceed with model selection

#Backwards Selection, AIC
ols_step_backward_aic(college_model)

#Create a dataframe removing the columns for the removed vars
df4_train <- df3_train[,-c(1,5,7,11,15)]
final_model <- lm(Grad.Rate ~., data=df4_train)

#Find MSE/MAE 
#Training MSE/MAE
mse(df4_train$Grad.Rate, final_model$fitted.values)
mae(df4_train$Grad.Rate, final_model$fitted.values)

#Testing MSE/MAE
mse(df3_test$Grad.Rate, predict(final_model,df3_test))
mae(df3_test$Grad.Rate, predict(final_model,df3_test))

#Compare to random guess, or average graduation rate.
mse(df3_train$Grad.Rate, mean(df3_train$Grad.Rate))
mae(df3_train$Grad.Rate, mean(df3_train$Grad.Rate))

################## Overfitting a Model ####################
overfit_model <- lm(Grad.Rate ~ (.)^2, data=df3_train)
summary(overfit_model) 

mse(df3_train$Grad.Rate, overfit_model$fitted.values)
mae(df3_train$Grad.Rate, overfit_model$fitted.values)

mse(df3_test$Grad.Rate, predict(overfit_model,df3_test))
mae(df3_test$Grad.Rate, predict(overfit_model,df3_test))

