# Chapter 14 Full Diagnostics

# Dataset: mtcars, included in base R.

# Packages Required: car, MASS, 
#                    stats (comes in base R, no need to download), olsrr

#Put R data set mtcars into a local dataset called "df"


library(MASS)
df <- Boston
attach(df)
dim(df)
#Get basic summary statistics of the variables:
summary(df)
#Ensure that the min and max are all valid values.
#Example zn (proportion of residential land zoned for lots over 25,000 sq.ft.)
#should be between 0% and 100%.

#What if we did have to remove a variable?
#Let's say we only wanted to look at crime rates below 50.
#In general, the statement would be:
#df <- df[var < #, ]
#You may need to look up various argument operators
#For example, != is "not equals to"
df2 <- df[df$crim < 50,] #This is saying to only keep the rows if
                         #crim < 50.
summary(df2) #Notice how the max is now < 50.


#Analyzing Categorical Variables
#Chas is our only categorical variable here.
table(chas)

#Bar Chart
chas_table <- table(chas)
barplot(chas_table, xlab = "Charles River Dummy Variable (1 = borders Charles River, 0 = no)",
        ylab = "Frequency")

#Boxplot of the response by categorical variable
boxplot(medv ~ chas)

#Numeric Graphs (boxplots, histograms)
hist(medv)
hist(crim)

boxplot(medv, xlab = "medv")
boxplot(crim,  xlab = "crim")

#Scatterplot Matrix (Be careful using these, not the main way of assessing
#if transformations are needed).
pairs(df)

#For readability, only include 4-6 variables per scatterplot matrix
pairs(df[,c(14,1,2,3,4)])
pairs(df[,c(14,5,6,7,8)])
pairs(df[,c(14,9,10,11,12,13)])

#Correlation Matrix
#Any |cor| > 0.8, potential collinearity issue.
#Remember to NOT interpret correlation between the categorical variable
#and the response.
cor(df)

#If categorical variables exist, remove them.
cor(df[,-4]) #chas is the 4th variable, so remove this.

#Partial Regression Plots (Partial Resisdual Plots):
library(car)
# the "~ ." means to use all other variables in the dataset"
full_model <- lm(medv ~ ., data=df)
crPlots(full_model)

#If pink line and blue line are about the same: no transformation necessary.
#If pink line differs greatly from blue line: Transformation needed.
#The pink line is a smoothed curve and is prone to outliers.
#Ideally, the smoothed curve is a straight line, not a curve.
#If there is a curve, a transformation is needed. Compare curve to common 
#graphs (1/X, X^2, sqrt(X), log(X))

#Potential nonlinear relationships:
#crim, slight curve, HOWEVER, smoothed curve may likely be due to outliers.
#rm, X^2 or 1/X
#dis, might be subtly curved; could use 1/X may be good.
#lstat, clear curve, use log(X), maybe 1/X.

#Other notes:
#chas, this is a dummy variable. Do not interpret the plot.
#rad, could potentially be used as a dummy variable.

#Create a model with the potential transformations to see if the plots
#are fixed with the transformed terms.
full_model_with_transformed <- lm(medv ~ . + I(rm^2)+I(1/dis)+I(log(lstat)), 
                                  data=df)
crPlots(full_model_with_transformed)
#All 3 plots of transformed terms look linear. I would proceed with these
#transformations, then conduct hypothesis tests if they are needed.

################# Looking at Outliers and Assessing Assumptions


######### Assessing Assumptions ##########
full_model <- lm(medv ~ .+I(rm^2)+I(1/dis)+I(log(lstat)), data=df)
plot(full_model)
#par(mfrow = c(2,2)) #Makes it so a 2x2 of graphs show up
#par(mfrow = c(1,1)) #Returns to 1x1.

#1st plot: Residuals vs. Fitted. Don't use, should use jackknife residual plot.
#2nd plot: Normal QQ Plot. Use to assess if errors are normally distributed.
#Here, the points are approximately on the line. Should use a 
#hypothesis test, but QQ plot looks good.
#3rd plot: Scale_location Plot. Don't use. Jackknife residual plot is better.
#4th plot: Visually assess both Cook's Distance and Leverage.
#Cook's Distance: Should be less than 1 for each point. 
#Leverage: Compare values to 2(k+1)/n. Can check more easily other ways.

#Normality: Has deviations at the tails. Decent chance it's violated.
#Can also Shapiro-Wilk Test
shapiro.test(full_model$residuals) #Indicates non-normality.

#Can run Box Cox transformation to see what transformation is needed.
boxCox(full_model)
#1/3 is in the interval. 1/2 may also be in the interval.
#I would try Y^(1/2) [or sqrt(Y)] 1st for interpretability, then Y^(1/3)
#if that doesn't work. Log(Y) may also be useful.

#How do I get Jackknife Residuals for residual plot?
#Use MASS package
library(MASS)
#Use model$fitted.values to get yhat
#Use studres(model_name) to get studentized residuals
plot(full_model$fitted.values, studres(full_model))
abline(h = 0) #No obvious nonlinear trend or non-constant variance.

######### Assessing Outliers ##########
#All from the MASS package
#Leverage: Compare values to 2(k+1)/n
#k=16, n=506, 2(17)/506=.1343874
tail(sort(hatvalues(full_model)), n=10) #Print 10 largest values, 6 in violation

#Cook's Distance: Compare values to 1
tail(sort(cooks.distance(full_model)), n=10) #Print 10 largest values

#Jackknife Residuals:
#Jackknife residuals follow t distribution with n-k-2 df.
#Compare to cutoff with upper 2.5%. 
t <- qt(.025, 506-16-2, lower.tail = FALSE)
print(t)

head(sort(studres(full_model)), n=20) #Print 20 lowest values, 7 in violation
tail(sort(studres(full_model)), n=20) #Print 20 highest values, 15 in violation

#Check all the values that are in violation. Are they plausible?
#In general, do not remove observations unless they are impossible
#or Cook's Distance indicates they are highly influential with 1 other violation 
#type.

#I would not remove observations here. But the most likely one to remove
#is observation 365. What if I did want to remove it?

df4 <- df[-c(365), ] #You would list out numbers if you wanted to remove more
                     # df[-c(364, 365),] would remove 2 observations
print(df4[c(364,365),]) #Notice that the observation numbers skip 365.

#After looking at everything, only normality is violated. Based on Box Cox
#transformation, I will try sqrt(Y). Repeat everything above with the
#new transformation to see if the violations are fixed and if any new outliers
#are detected.

full_model2 <- lm(sqrt(medv) ~ .+I(rm^2)+I(1/dis)+I(log(lstat)), data=df)
plot(full_model2)
summary(full_model2) #Normality still doesn't look great. Let's look
#at the residuals themselves.

library(car)
shapiro.test(full_model2$residuals) #Still violated

residual_plotting <- function(residuals){
  m <- mean(residuals)
  s <- sd(residuals)
  hist_data <- hist(residuals, breaks=24)
  x_values <- seq(min(residuals), max(residuals), length = 200)
  y_values <- dnorm(x_values, mean = mean(residuals), sd = sd(residuals)) 
  y_values <- y_values * diff(hist_data$mids[1:2]) * length(residuals) 
  lines(x_values, y_values, lwd = 2)
}
residual_plotting(full_model2$residuals) #Plot looks okay,   
#Normality might be violated, but not strongly. This assumption is robust,
#so the model is likely still useful.

residual_plotting(full_model$residuals)

#Overall: Looking at the normality plots, I would continue with Y.
#Y and sqrt(Y) both look equally okay, and Y is easier to interpret.

##############  Checking Collinearity #################
#Use olsrr library has VIF function
library(olsrr)
#Prevent R  from using scientific notation:
options(scipen = 20)
ols_coll_diag(full_model)

#rm and rm^2 have very high VIF, likely collinear with each other.
#lstat and log(lstat) also of concern.

#From the Condition Index, you can look at the rows with CI > 30
#to find which variables are collinear or multicollinear with one another.

#For each CI > 30, if a high proportion is listed for certain variables in that
#index, those variables are collinear/multicollinear.

#In the largest vector, rm = .996 and rm^2 = .972, so they are likely collinear.
#For lstat, it's a little harder to determine. Vector 14 has the highest
#proportion for lstat (.432), which is matched by nox (.498) and ptratio (.311).
#log(lstat) has only .01 for 14, indicating that the other 2 variables
#may be what it is collinear with.

#Try standardizing or centering the variables first.
#Note that the log(X) transformation cannot use negative values (or 0)
#so add a constant to the values
df$lstat <- ((lstat-mean(lstat))/sd(lstat)) + (min(lstat)+1) 
df$rm <- (rm-mean(rm))/sd(rm)

#Rerun the model and recheck.
full_model_3 <- lm(medv ~ .+I(rm^2)+I(1/dis)+I(log(lstat)), data=df)
ols_coll_diag(full_model_3)

#Issue for rm is fixed. lstat still has an issue. I would remove the
#transformation and continue.
full_model_4 <- lm(medv ~ .+I(rm^2)+I(1/dis), data=df)
ols_coll_diag(full_model_4) 

#All VIF values are fine.

#Since we removed a term, it is best practice to once again recheck the
#assumptions as removing that predictor may have lead to a change in the
#fit model.

plot(full_model_4) 
plot(full_model_4$fitted.values, studres(full_model))
abline(h = 0) #No obvious nonlinear trend or non-constant variance.
#The linearity assumption may have weakened slightly, but still looks okay.
#Normality is still not great, but will likely be fine due to the fact
#that the assumption is robust.

##########################################
#Refer back to the chapter 16 code on what
#dataset we were using and what full model we used.
#Model Selection

# Set Seed to ensure results are repeatable.
set.seed(1)
library(MASS)
df <- Boston
attach(df)
dim(df)
#Put dataset we are using into dataset called "full".
full <- df

#Random select observation numbers for training set and test set.
#This is a moderate size, so 50/50 will be fine.
train=sample(1:nrow(full),nrow(full)*0.50) #Put 50% into training set.
test=(-train) #Remaining observations are put into testing set.

#Split dataset into 2 sets: train_set and test_set.
train_set <- full[train,]
test_set <- full[test,]

print(train_set)
print(test_set)

# Selection Types
attach(train_set)

# From diagnostics, we came up with the following model:
full_model <- lm(medv ~ .+I(rm^2)+I(1/dis), data=train_set)

library(olsrr)
########  Best model from (2^p)-1 models: BE CAREFUL, THIS TOOK MY COMPUTER
#ABOUT 10 MINUTES TO RUN
#model_all <- ols_step_all_possible(full_model)
#print(model_all)
head(model_all[order(model_all$adjr, decreasing = T),])
#plot(model_all)
head(model_all[order(model_all$aic, decreasing = F),])

######### Backwards Selection
######Backwards Stepwise- Use p-value as criteria
model_backward <- ols_step_backward_p(full_model,prem = 0.1 ,details=TRUE)
print(model_backward)
plot(model_backward)

#Using AIC:
model_backward2 <- ols_step_backward_aic(full_model,details=TRUE)
print(model_backward2)

######### Forwards Selection
model_forward <- ols_step_forward_p(full_model, penter = 0.1, details=TRUE)
print(model_forward)

#Use ols_step_forward_aic to use AIC instead of p-values.
model_forward_AIC <- ols_step_forward_aic(full_model, details=TRUE)
print(model_forward_AIC)
plot(model_forward_AIC)


######### Piecewise Selection
model_step1 <- ols_step_both_p(full_model, pent = 0.1, prem = 0.3, details=T)
print(model_step1)

model_step2 <- ols_step_both_aic(full_model, details=T)
print(model_step2)

######### Checking Reliability and Model Fit
df2 <- train_set[,-c(2)] #Dropping zn
df2

final_model <- lm(medv ~ .+I(rm^2) + I(1/dis), data=df2)
summary(final_model)

library(Metrics)
#Calculate y-hats for training model.
pred_train <- predict(final_model, train_set)
mse(train_set$medv, pred_train)

pred_test <- predict(final_model, test_set)
mse(test_set$medv, pred_test)
#The training MSE is larger than the testing MSE, which does indicate
#some overfitting on the training data.
#The difference it not too extreme, so overfitting would be a minimal
#issue here. If this was an issue, I would reduce the training set
#down to 100 or use a more extreme cutoff in model selection.

#Calculate y-hats for training model.
pred_train <- predict(final_model, train_set)
mae(train_set$medv, pred_train)

pred_test <- predict(final_model, test_set)
mae(test_set$medv, pred_test)



#Overfit Data
big_model <- lm(medv ~ (.)^2, data=train_set)

pred_train <- predict(big_model, train_set)
mae(train_set$medv, pred_train)

pred_test <- predict(big_model, test_set)
mae(test_set$medv, pred_test)

#Notice how the testing MAE is about the same, even though a much
#larger model is used that has a lower training MAE.

#Even more overfit data:
big_model <- lm(medv ~ (.)^3, data=train_set)

pred_train <- predict(big_model, train_set)
mae(train_set$medv, pred_train)

pred_test <- predict(big_model, test_set)
mae(test_set$medv, pred_test)

#Notice how training MAE is extremely small but testing MAE is extremely large.
#Also the model may have too many parameters in it
#which is causing the error.
