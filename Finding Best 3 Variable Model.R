######################Finding Best 3 Variable Model##############################
attach (medexpense_data)
SMOKER<-ifelse(smoker=='yes', 1,0)
GENDER<-ifelse(gender=='male', 1,0)
OBESE<-ifelse(bmi>30, 1,0)
OBESE_SMOKER<-(OBESE*SMOKER)
AGE2<- (age*age)

NEW_DATA<- data.frame(medical_expenses, age, bmi, AGE2, children, SMOKER, 
                      GENDER, OBESE, OBESE_SMOKER)
library(leaps)

REG_SUBETS<- regsubsets(medical_expenses~ age+ bmi+ AGE2+ children+ SMOKER+ 
                          GENDER+ OBESE+ OBESE_SMOKER, data=DATASET2, nvmax=8)

summary(REG_SUBETS)

REG_SUMMARY<- summary(REG_SUBETS)
names(REG_SUMMARY)
REG_SUMMARY$adjr2
plot(REG_SUMMARY$adjr2)       

BEST3_VARIABLE_MODEL<-lm(medical_expenses~age+SMOKER+OBESE_SMOKER)

summary(BEST3_VARIABLE_MODEL)
