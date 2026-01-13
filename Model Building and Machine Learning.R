
##################Medical Expenses Data#####################################

attach(medexpense_data)
names(medexpense_data)
dim(medexpense_data)
str(medexpense_data)
options(scipen = 999)###eliminates scientific notation
#####################Exploratory Data Analyse (EDA)############################
library(psych)
describe(medexpense_data)
plot(age, medical_expenses)
cor(age, medical_expenses)
hist(medical_expenses)

DATA_FOR_CORRELATION_MATRIX<-data.frame(medical_expenses, age, bmi, children)
CORRELATION_MATRIX2<-cor(DATA_FOR_CORRELATION_MATRIX)

table(gender)
table(smoker)

TABLE<-table(gender, smoker)

prop.table(TABLE) #conditional probabilities

###########MODEL 1 Interpreting Confidence Intervals####################
MODEL1<-lm(medical_expenses~age+bmi+children)
summary(MODEL1)
anova(MODEL1)
confint(MODEL1)

###########MODEL 2 Defining Dummy Variables####################################
SMOKER<-ifelse(smoker=="yes", 1,0)
GENDER<-ifelse(gender=="male", 1,0)
MODEL2<-lm(medical_expenses~age+bmi+children+SMOKER+GENDER)
summary(MODEL2)
###############MODEL 3 Defining New  Variables##############################
OBESE<-ifelse(bmi>30, 1,0)
OBESE

MODEL3<-lm(medical_expenses~age+OBESE+children+SMOKER+GENDER)
summary(MODEL3)
anova(MODEL3)

#################Model 4 Defining Interaction Variables#####################
OBESE_SMOKER<-(OBESE*SMOKER) ###Must be obese and a smoker to get 1
OBESE_SMOKER

MODEL4<-lm(medical_expenses~age+OBESE+children+SMOKER+GENDER+OBESE_SMOKER)
summary(MODEL4)

FITTED_VALUES<-fitted(MODEL4)
FITTED_VALUES

RESIDUAL_VALUES<-resid(MODEL4)
RESIDUAL_VALUES

library(Metrics)
rmse(medical_expenses, FITTED_VALUES)######actual and fitted

mae(medical_expenses, FITTED_VALUES)######actual and fitted


#################Model 5 SQUARED TERMS (POLYNOMIAL REGRESSION)############
AGE2<- (age*age)
AGE2

MODEL5<-lm(medical_expenses~age+AGE2+OBESE+children+SMOKER+GENDER+OBESE_SMOKER)
summary(MODEL5)



#################Model Selection##################################
DATASET2<-data.frame(medical_expenses, age, AGE2, bmi, children, SMOKER, 
                    GENDER, OBESE, OBESE_SMOKER)

library(leaps)

REG_SUBETS<- regsubsets(medical_expenses~ age+ AGE2+ bmi+ children+ SMOKER+ 
                        GENDER+ OBESE+ OBESE_SMOKER, data=DATASET2, nvmax=8)
REG_SUMMARY<-summary(REG_SUBETS)

names(REG_SUMMARY)
REG_SUMMARY$adjr2

BEST3_VARIABLE_MODEL<-lm(medical_expenses~age+SMOKER+OBESE_SMOKER, data=medexpense_data)

summary(BEST3_VARIABLE_MODEL)

