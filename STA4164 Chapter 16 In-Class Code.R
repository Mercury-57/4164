library(ISLR)
attach(Credit)
head(Credit)
set.seed(12)

df <- Credit
df$Debt <- df$Balance + rnorm(400, 200, 20)

#Income, Balance, Cards, Debt to predict credit score

full_model <- lm(Rating ~ Income + Balance + Cards + Debt,
                 data=df)
summary(full_model)
#Use alpha = 0.10
#Remove Cards
model2 <- lm(Rating ~ Income + Balance + Debt,
             data=df)
summary(model2)
#Remove Debt
model3 <- lm(Rating ~ Income + Balance,
             data=df)
summary(model3)
#Final Model


#Forward Selection
modelA <- lm(Rating ~ Income, data=df)
modelB <- lm(Rating ~ Balance, data=df)
modelC <- lm(Rating ~ Cards, data=df)
modelD <- lm(Rating ~ Debt, data=df)
summary(modelA)
summary(modelB)
summary(modelC)
summary(modelD)
#Add Debt to the model

modelE <- lm(Rating ~ Debt + Income, data=df)
modelF <- lm(Rating ~ Debt + Balance, data=df)
modelG <- lm(Rating ~ Debt + Cards, data=df)
summary(modelE)
summary(modelF)
summary(modelG)
#Add Income to the model

modelH <- lm(Rating ~ Debt + Income + Balance, data=df)
modelI <- lm(Rating ~ Debt + Income + Cards, data=df)
summary(modelH)
summary(modelI)
#Add balance

#In stepwise: remove debt for being nonsignificant (at alpha = .10)
modelK <- lm(Rating ~ Income + Balance, data=df)
summary(modelK)

modelL <- lm(Rating ~ Income + Balance + Debt, data=df)
modelM <- lm(Rating ~ Income + Balance + Cards, data=df)
summary(modelL)
summary(modelM)

modelJ <- lm(Rating ~ Debt + Income + Balance + Cards, data=df)
summary(modelJ)


#Stop here, have a model with Debt, Income, and balance
#In stepwise, income and balance

###################################
library(olsrr)
ols_step_all_possible(full_model)

ols_step_backward_p(full_model, p_val=0.1, details=T)
ols_step_forward_p(full_model, p_val=0.1)
ols_step_both_p(full_model, p_enter=0.1, p_remove=0.1)

ols_step_backward_aic(full_model)

#Resultant Model: Income and Balance
final_model <- lm(Rating ~ Income + Balance)
summary(final_model)


#Compare Actual Values of Y
df$Rating
#To predicted values of Y
final_model$fitted.values
library(Metrics)

#Actual values of Y: Rating
#Predicted Values of Y: final_model$fitted.values
mse(df$Rating, final_model$fitted.values)
mae(df$Rating, final_model$fitted.values)

####Training/Testing
dim(df)

train_obs <- sample(1:nrow(df), 0.5*nrow(df), replace=FALSE)

train_set <- df[train_obs,]
dim(train_set)

test_obs <- -train_obs
test_set <- df[test_obs,]
dim(test_set)

#####################
full_model_train <- lm(Rating ~ Income + Balance + Cards + Debt,
                       data=train_set)
ols_step_backward_p(full_model_train)

final_model_train <- lm(Rating ~ Income + Balance, data=train_set)
#Training MSE and MAE
mse(train_set$Rating, final_model_train$fitted.values)
mae(train_set$Rating, final_model_train$fitted.values)

#Testing MSE and MAE
test_fitted.value <- predict(final_model_train, test_set)
mse(test_set$Rating, test_fitted.value)
mae(test_set$Rating, test_fitted.value)
