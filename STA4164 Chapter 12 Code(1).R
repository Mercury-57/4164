library(ISLR)

df <- Credit

attach(df)
#Age and Student in Model

full_model <- lm(Rating ~ Age + Student + Age*Student, data=df)
summary(full_model)

#Force R to Make "No" = 1
model <- lm(Rating ~ Age + relevel(Student, ref="Yes") + Age*relevel(Student, ref="Yes"), data=df)
summary(model)

####### Hypothesis Tests ########
#Test for Coincidence
reduced_coin <- lm(Rating ~ Age, data=df)
anova(reduced_coin, full_model)

#Test for Parallemism
reduced_parallel <- lm(Rating ~ Age + Student)
anova(reduced_parallel, full_model)

#Test for Equal Intercepts
anova(reduced_coin, reduced_parallel)


######### Use a dataset where the variables are already coded:
attach(mtcars)
print(mtcars)

#For Number of cylinders, we need to use as.factor to make R treat it as a dummy variable.
model <- lm(mpg ~ wt + as.factor(cyl) + wt*as.factor(cyl))
summary(model)

bad_model <- lm(mpg ~ wt + cyl + wt*cyl)
summary(bad_model)

#Since am (Transmission, 0=Auto, 1=Manual) are 0's and 1's, it's already in dummy variable form.
#Use wt and transmission to predict mpg,
model <- lm(mpg ~ wt + am + wt*am)
summary(bad_model)

ok_model <- lm(mpg ~ wt + as.factor(am) + wt*as.factor(am))
summary(ok_model)


#Test for Coincidence
reduced_model <- lm(mpg ~ wt, data=mtcars)
anova(reduced_model, model)

#Test for Parallelism
reduced_model2 <- lm(mpg ~ wt + as.factor(cyl), data=mtcars)
anova(reduced_model2, model)






