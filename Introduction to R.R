# This is a comment

## basic Commands --------------------------------

# Vectors

x <- c(1,3,2,5)
print(x)
x

x = c(1, 6, 2)

#Unknown Function
?c

## Length Function
length(x)
y = c(3, 1, 2)
z = x+y
print(z)

# Matricies --------------------------------------------------
?matrix

x = matrix(data=c(1,2,3,4), nrow=2, ncol=2)
print(x)
x = matrix(c(1,2,3,4), 2, 2)
print(x)
y = matrix(c(1,2,3,4), nrow = 2, ncol = 2, byrow = TRUE)
print(y)
# Simulating Data

?rnorm
x = rnorm(n = 50, mean = 0, sd = 1)
summary(x)
mean(x)
median(x)
sd(x)

y = x^2
print(y)
y = log(x) #Default for log is base e.
print(y) #NaN = Not a Number

# Correlation between two variables -----------------------------------
#Set seed to ensure replicability when randomly generating numbers.
set.seed(1234)
x = rnorm(50)
y = x + rnorm(50, mean=50, sd=.1)

cor(x,y)

#Basic Scatterplot
plot(x, y)

plot(x, y, xlab = "This is the x-axis.",
     ylab = "This is the y-axis.",
     main = "Plot of X vs. Y") #See ggplot2 for prettier plots.

## Indexing Data -------------------------------------------

A = matrix(1:16, nrow=4, ncol=4)
A


# 2nd row, 3rd column
A[2,3]

# 1st-3rd row, 2nd-4th column
A[1:3,2:4]

# 1st and 3rd row, 4th column
A[c(1,3), 4]

# 1st row only: Looking at the first observation
A[1, ]

# 2nd column only
A[ ,2]

#Dimension of a matrix
dim(A)




# Inputting Data ---------------------------------------------
#METHOD A
# Click on Import Dataset in the top right.
# Click "From Excel"
# Click the "Browse" button on the top right and navigate where you saved the
#excel file.
# Find the file and select it. Then select import.

# Finally, turn it into a dataframe.
# dataname <- data.frame(ExcelFileName)
df <- data.frame(CH05Q01)

#METHOD B
# Make sure the Excel file is saved as a .csv file (or download the .csv file instead)
# In the top left, Click Session -> Set Working Directory -> Choose Directory
# Click the folder that has the .csv file.
# Run the following command:
# dataframename = read.csv(file = "filename.csv")
df2 <- read.csv(file = "CH05Q01.csv")

# Print out the entire dataset
print(df)

#Print out just the "AGE" Column
print(df$AGE)

#Print out DRYWGT and a histogram of it.
print(df$DRYWGT)
hist(df$DRYWGT)


#Working with 1 dataset
#You can use "attach" if you are working with just 1 dataset.
#You no longer need to use "df$" to specify which dataset the column is coming from.
attach(df)
print(AGE)

#Looking at a dataset
print(df[1,1])#1st row, 1st column
print(df[1,"AGE"])#1st row, variable AGE
print(df[ ,"DRYWGT"]) #every DRYWGT value


#----------------------------------------------------------------
#Simple Linear Regression
#Scatterplot
plot(AGE, DRYWGT)

#Simple Linear Regression: lm()
#model = lm(Y ~ X1, data=dataset)
model = lm(DRYWGT ~ AGE , data=df)
  
#See coefficients:
print(model)

#Results/Output
summary(model)

#See Plots (Residual Plot, Normal Probability Plot, 
#           Scale/Location Plot, Residuals vs Leverage Plot)
plot(model)

#ANOVA
anova(model)

#Plot the scatterplot with line of best fit.
plot(AGE, DRYWGT)
abline(model)

#95% Confidence Interval for Slope/Intercept
confint(model)

#90% Confidence Interval
confint(model, level = 0.90)

#Do a confidence interval for the mean of Y at age = 11.
age_predict <- data.frame(AGE=11)
predict(model, newdata=age_predict, interval="confidence")

#Do a prediction interval for the next value of Y at age = 11.
predict(model, newdata=age_predict, interval="prediction")

#Do a confidence interval/prediction interval for Y at ages 10, 11, and 12
age_predict2 <- data.frame(AGE=c(10,11,12))
predict(model, newdata=age_predict2, interval="confidence")
predict(model, newdata=age_predict2, interval="prediction")



######################### Transform a variable
#Compare AGE vs ln(DRYWGT) 
plot(AGE, log(DRYWGT))

#When using transformations in the "lm" function,
#you must use the I() function to use the transformation.
model2 <- lm(I(log(DRYWGT)) ~ AGE, data=df)
plot(AGE, log(DRYWGT))
abline(model2)

