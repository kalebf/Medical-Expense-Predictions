################ Excel Cleaned Medical Expenses Data #################
attach(clean_data)
str(clean_data)
summary(clean_data)
###########EDA##################

library(psych)
describe(clean_data)
hist(medical_expenses)
hist(age)
plot(medical_expenses, age) ######makes no sense### mixing dependent and independent variables
plot(age, medical_expenses) ########much more sense
cor(age, medical_expenses) ####doesn't work bc of NA
cor(age, medical_expenses, use = 'complete.obs') ######checks corilarion between 2 variables


CORRELATION_DATA <-data.frame(medical_expenses, age, bmi) ####data frame
CORRELATION_MATRIX<-cor(CORRELATION_DATA, use = 'complete.obs') ####correlation matrix
CORRELATION_MATRIX#######shows matrix

