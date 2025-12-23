#Stats 214

install.packages("ggplot2")
library(ggplot2)

#here we can see the structure of our dataset
str(student_lifestyle_dataset)

#number of variables
ncol(student_lifestyle_dataset)
#8

#sample size
nrow(student_lifestyle_dataset)
#2,000
#----------------------------------------------------------------------------------------
#our data came cleaned by the author of the dataset so we did not have to do any cleaning ourselves
#even though it came cleaned, i wanted to confirm
check_unique_values <- unique(student_lifestyle_dataset$GPA)
check_unique_values

check_unique_values <- unique(student_lifestyle_dataset$Study_Hours_Per_Day)
check_unique_values

check_unique_values <- unique(student_lifestyle_dataset$Extracurricular_Hours_Per_Day)
check_unique_values

check_unique_values <- unique(student_lifestyle_dataset$Sleep_Hours_Per_Day)
check_unique_values

check_unique_values <- unique(student_lifestyle_dataset$Social_Hours_Per_Day)
check_unique_values

check_unique_values <- unique(student_lifestyle_dataset$Physical_Activity_Hours_Per_Day)
check_unique_values

check_unique_values <- unique(student_lifestyle_dataset$Stress_Level)
check_unique_values
#no NA's, meaning our data is clean so, we're good!

#----------------------------------------------------------------------------------------
#this part is to look at the distributions of the data
#histogram of GPA
ggplot(student_lifestyle_dataset, aes(x = GPA)) +
  geom_histogram(binwidth = 0.10, fill = "skyblue", color = "black") +
  labs(title = "Distribution of GPA", x = "GPA", y = "Frequency")
#GPA appears to be normally distributed

#histogram of Study Hours
ggplot(student_lifestyle_dataset, aes(x = Study_Hours_Per_Day)) +
  geom_histogram(binwidth = 0.1, fill = "blue", color = "black") +
  labs(title = "Distribution of Study Hours", x = "Study_Hours_Per_Day", y = "Frequency")
#Study Hours per day also appears to be normally distributed

#histogram of Extracurricular Hours
ggplot(student_lifestyle_dataset, aes(x = Extracurricular_Hours_Per_Day)) +
  geom_histogram(binwidth = 0.10, fill = "skyblue", color = "black") +
  labs(title = "Distribution of Extracurricular Hours", x = "Extracurricular Hours", y = "Frequency")
#Extracurricular Hours per day looks to follow a normal distribution

#histogram of Sleep Hours
ggplot(student_lifestyle_dataset, aes(x = Sleep_Hours_Per_Day)) +
  geom_histogram(binwidth = 0.1, fill = "blue", color = "black") +
  labs(title = "Distribution of Sleep Hours", x = "Study_Hours_Per_Day", y = "Frequency")
#Sleep Hours per day, normally distributed

#histogram of Social Hours
ggplot(student_lifestyle_dataset, aes(x = Social_Hours_Per_Day)) +
  geom_histogram(binwidth = 0.1, fill = "blue", color = "black") +
  labs(title = "Distribution of Social Hours", x = "Social_Hours_Per_Day", y = "Frequency")
#Social Hours per day appears to right-skewed

#histogram of Physical Activity Hours
ggplot(student_lifestyle_dataset, aes(x = Physical_Activity_Hours_Per_Day)) +
  geom_histogram(binwidth = 0.1, fill = "blue", color = "black") +
  labs(title = "Distribution of Physical Activity Hours Per Day", x = "Physical_Activity_Hours_Per_Day", y = "Frequency")
#Physical Activity hours also has a right-skewed distribution

#----------------------------------------------------------------------------------------
#look at the relationship between variables
#scatterplot of Study Hours vs GPA
ggplot(student_lifestyle_dataset, aes(x = Study_Hours_Per_Day, y = GPA)) +
  geom_point(color = "blue") +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  labs(title = "Study Hours vs GPA", x = "Study_Hours_Per_Day", y = "GPA")
#positive linear correlation

#scatterplot of Extracurricular Activity vs GPA
ggplot(student_lifestyle_dataset, aes(x = Extracurricular_Hours_Per_Day, y = GPA)) +
  geom_point(color = "blue") +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  labs(title = "Extracurricular Activity vs GPA", x = "Extracurricular_Hours_Per_Day", y = "GPA")
#this plot suggests little to no linear relationship between extracurricular hours and GPA in this dataset

#scatterplot of Sleep Hours vs GPA
ggplot(student_lifestyle_dataset, aes(x = Sleep_Hours_Per_Day, y = GPA)) +
  geom_point(color = "blue") +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  labs(title = "Sleep Hours vs GPA", x = "Sleep_Hours_Per_Day", y = "GPA")
#this plot suggests that sleep hours by themselves do not explain much variation in GPA in our model

#scatterplot of Social Hours vs GPA
ggplot(student_lifestyle_dataset, aes(x = Social_Hours_Per_Day, y = GPA)) +
  geom_point(color = "blue") +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  labs(title = "Social Hours vs GPA", x = "Social_Hours_Per_Day", y = "GPA")
#this plot has a slight negative linear correlation

#scatterplot of Physical Activity vs GPA
ggplot(student_lifestyle_dataset, aes(x = Physical_Activity_Hours_Per_Day, y = GPA)) +
  geom_point(color = "blue") +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  labs(title = "Physical Activity vs GPA", x = "Physical_Activity_Hours_Per_Day", y = "GPA")
#negative linear correlation

#----------------------------------------------------------------------------------------

#simple linear regression model 
#Study Hours vs GPA
lm_of_study_hours <- lm(GPA ~ Study_Hours_Per_Day, data = student_lifestyle_dataset)
summary(lm_of_study_hours)

#Sleep_Hours_Per_Day vs GPA
lm_of_sleep_hours <- lm(GPA ~ Sleep_Hours_Per_Day, data = student_lifestyle_dataset)
summary(lm_of_sleep_hours)

#Social_Hours_Per_Day vs GPA
lm_of_social_hours <- lm(GPA ~ Social_Hours_Per_Day, data = student_lifestyle_dataset)
summary(lm_of_social_hours)

#Extracurricular_Hours_Per_Day vs GPA
lm_of_extracurricular_hours <- lm(GPA ~ Extracurricular_Hours_Per_Day, data = student_lifestyle_dataset)
summary(lm_of_extracurricular_hours)

#Physical_Activity_Hours_Per_Day vs GPA
lm_of_physical_activity_hours <- lm(GPA ~ Physical_Activity_Hours_Per_Day, data = student_lifestyle_dataset)
summary(lm_of_physical_activity_hours)

#----------------------------------------------------------------------------------------
#full linear regression model
lm_model <- lm(GPA ~ Study_Hours_Per_Day + Sleep_Hours_Per_Day + Extracurricular_Hours_Per_Day
               + Social_Hours_Per_Day + Physical_Activity_Hours_Per_Day + Stress_Level, data = student_lifestyle_dataset)
summary(lm_model)

#----------------------------------------------------------------------------------------
#linear regression model with physical activity removed since it produces NA values
lm_model_no_physical <- lm(GPA ~ Study_Hours_Per_Day + Sleep_Hours_Per_Day + Extracurricular_Hours_Per_Day
                           + Social_Hours_Per_Day + Stress_Level, data = student_lifestyle_dataset)
summary(lm_model_no_physical)
#----------------------------------------------------------------------------------------
library(car)
#we need to use lm_model_no_physical 
#  since if you used lm_model (with physical activity)
#    you'd get an error that there are aliased coefficients in the model
vif(lm_model_no_physical)
#our variance inflation factors all look good since they are all below 10

#----------------------------------------------------------------------------------------

#plot of residuals
#detecting model lack of fit with residuals =
#residual plot for full model
plot(lm_model$fitted.values, lm_model$residuals,
     xlab="GPA", ylab="Residuals",
     main="Residual Plot")
abline(h=0, col="red") #adds lines to a plot
#our plot looks good since residuals seem to be random and not hold a pattern
#the residuals appear randomly scattered around zero with no systematic pattern across the range of fitted values, 
# suggesting that our linearity and constant variance assumptions are reasonable

#----------------------------------------------------------------------------------------
library(olsrr)
sld <- student_lifestyle_dataset
head(sld)

sld = subset(sld, select = -c(Student_ID, Physical_Activity_Hours_Per_Day))

#our base model for reference
base_model <- lm(GPA ~ ., data = sld)
summary(base_model)

#forward selection
ols_step_forward_p(base_model, p_val = 0.05, details = TRUE)
#variables selected: Study_Hours_Per_Day, Extracurricular_Hours_Per_Day 

#backward elimination
ols_step_backward_p(base_model, prem = 0.05, details = TRUE)
#variables removed: Social_Hours_Per_Day 
#we choose to use backward elimination as our variable selection method

#step-wise
ols_step_both_p(base_model, p_enter = 0.05, p_remove = 0.1, details = TRUE)
#variables remained: Study_Hours_Per_Day, Extracurricular_Hours_Per_Day 

#all possible
ols_step_all_possible(base_model)

#ols_step_best_subset(base_model, metric = "rsquare")

#----------------------------------------------------------------------------------------
#random things i tested/looked into

#linear regression model without stress level
#lm_model_no_stress <- lm(GPA ~ Study_Hours_Per_Day + Sleep_Hours_Per_Day + Social_Hours_Per_Day + Physical_Activity_Hours_Per_Day, data = student_lifestyle_dataset)
#summary(lm_model_no_stress)

#regression model we'd have if we used forward selection or step-wise as our variable selection method.
lm_modellll <- lm(GPA ~ Study_Hours_Per_Day + Sleep_Hours_Per_Day, data = student_lifestyle_dataset)
summary(lm_modellll)
#our model where we use only the suggestions from the backward elimination produces a higher adjusted R squared, 
#   so we will keep the variables forward and step-wise selection are telling us to remove

vif(lm_modellll)

#----------------------------------------------------------------------------------------
#exploring interaction terms
interaction_term_model <- lm(GPA ~ (.)^2, data = subb)
summary(interaction_term_model)
#the p-values for the interaction terms aren't accepted at our alpha level of 0.05, so we won't use them in our model

#exploring higher order terms
second_order_study_hours_model <- lm(GPA ~ . + I(Social_Hours_Per_Day^2), data = subb)
summary(second_order_study_hours_model)
#i tried second order terms for all variables but it did not improve our adjusted R squared,
#  nor were any of the p-values greater than 0.05

#----------------------------------------------------------------------------------------
#our final model
final_model <- lm(GPA ~ Study_Hours_Per_Day + Sleep_Hours_Per_Day + Extracurricular_Hours_Per_Day + Stress_Level, data = student_lifestyle_dataset)
summary(final_model)