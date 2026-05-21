df=read.csv("C:\\Users\\hadee\\Downloads\\archive\\mental_health_dataset.csv",header=TRUE,sep=",")
df
num_df=data.frame(age=df$age,stress_level=df$stress_level,df$sleep_hours,df$physical_activity_days,df$depression_score,df$anxiety_score,df$social_support_score,df$productivity_score)
num_df
###################################################
quantile(df$age)
quantile(df$stress_level)
quantile(df$sleep_hours)
quantile(df$physical_activity_days)
quantile(df$depression_score)
quantile(df$anxiety_score)
quantile(df$social_support_score)
quantile(df$productivity_score)
###################################################
mean(df$age)
mean(df$stress_level)
mean(df$sleep_hours)
mean(df$physical_activity_days)
mean(df$depression_score)
mean(df$anxiety_score)
mean(df$social_support_score)
mean(df$productivity_score)
###################################################
sd(df$age)
sd(df$stress_level)
sd(df$sleep_hours)
sd(df$physical_activity_days)
sd(df$depression_score)
sd(df$anxiety_score)
sd(df$social_support_score)
sd(df$productivity_score)
###################################################
summary_stats = data.frame(
  mean   = sapply(df, mean, na.rm = TRUE),
  median = sapply(df, median, na.rm = TRUE),
  sd     = sapply(df, sd, na.rm = TRUE),
  min    = sapply(df, min, na.rm = TRUE),
  max    = sapply(df, max, na.rm = TRUE)
)
summary_stats
###################################################
sum(df$gender == 'Male')
sum(df$gender == 'Female')
sum(df$gender != 'Male' & df$gender != 'Female')
sum(df$employment_status == 'Employed')
sum(df$employment_status == 'Unemployed')
sum(df$employment_status == 'Student')
sum(df$employment_status == 'Self-employed')
sum(df$work_environment == 'Remote')
sum(df$work_environment == 'On-site')
sum(df$work_environment == 'Hybrid')
sum(df$mental_health_history == 'Yes')
sum(df$mental_health_history == 'No')
sum(df$seeks_treatment == 'Yes')
sum(df$seeks_treatment == 'No')
sum(df$mental_health_risk == 'Low')
sum(df$mental_health_risk == 'Medium')
sum(df$mental_health_risk == 'High')


#,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,stress_level,,,,,,,,,,,,,,,,,,,,,,#

#### stress_level_18_29
stress_level_18_29=c()

for (i in seq(nrow(df))) {
  
  if(df$age[i]>=18&df$age[i]<=29){
    stress_level_18_29=append(stress_level_18_29,df$stress_level[i])
  }
}

mean(stress_level_18_29)
median(stress_level_18_29)
sd(stress_level_18_29)
max(stress_level_18_29)
min(stress_level_18_29)


#### stress_level_30_41
stress_level_30_41=c()

for (i in seq(nrow(df))) {
  
  if(df$age[i]>=30&df$age[i]<=41){
    stress_level_30_41=append(stress_level_30_41,df$stress_level[i])
  }
}

mean(stress_level_30_41)
median(stress_level_30_41)
sd(stress_level_30_41)
max(stress_level_30_41)
min(stress_level_30_41)





#### stress_level_42_53
stress_level_42_53=c()

for (i in seq(nrow(df))) {
  
  if(df$age[i]>=42&df$age[i]<=53){
    stress_level_42_53=append(stress_level_42_53,df$stress_level[i])
  }
}

mean(stress_level_42_53)
median(stress_level_42_53)
sd(stress_level_42_53)
max(stress_level_42_53)
min(stress_level_42_53)



#### stress_level_54_65
stress_level_54_65=c()

for (i in seq(nrow(df))) {
  
  if(df$age[i]>=54&df$age[i]<=65){
    stress_level_54_65=append(stress_level_54_65,df$stress_level[i])
  }
}

mean(stress_level_54_65)
median(stress_level_54_65)
sd(stress_level_54_65)
max(stress_level_54_65)
min(stress_level_54_65)











#,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,sleep_hours,,,,,,,,,,,,,,,,,,,,,,#

#### sleep_hours_18_29
sleep_hours_18_29=c()

for (i in seq(nrow(df))) {
  
  if(df$age[i]>=18&df$age[i]<=29){
    sleep_hours_18_29=append(sleep_hours_18_29,df$sleep_hours[i])
  }
}

mean(sleep_hours_18_29)
median(sleep_hours_18_29)
sd(sleep_hours_18_29)
max(sleep_hours_18_29)
min(sleep_hours_18_29)


#### sleep_hours_30_41
sleep_hours_30_41=c()

for (i in seq(nrow(df))) {
  
  if(df$age[i]>=30&df$age[i]<=41){
    sleep_hours_30_41=append(sleep_hours_30_41,df$sleep_hours[i])
  }
}

mean(sleep_hours_30_41)
median(sleep_hours_30_41)
sd(sleep_hours_30_41)
max(sleep_hours_30_41)
min(sleep_hours_30_41)





#### sleep_hours_42_53
sleep_hours_42_53=c()

for (i in seq(nrow(df))) {
  
  if(df$age[i]>=42&df$age[i]<=53){
    sleep_hours_42_53=append(sleep_hours_42_53,df$sleep_hours[i])
  }
}

mean(sleep_hours_42_53)
median(sleep_hours_42_53)
sd(sleep_hours_42_53)
max(sleep_hours_42_53)
min(sleep_hours_42_53)



#### sleep_hours_54_65
sleep_hours_54_65=c()

for (i in seq(nrow(df))) {
  
  if(df$age[i]>=54&df$age[i]<=65){
    sleep_hours_54_65=append(sleep_hours_54_65,df$sleep_hours[i])
  }
}

mean(sleep_hours_54_65)
median(sleep_hours_54_65)
sd(sleep_hours_54_65)
max(sleep_hours_54_65)
min(sleep_hours_54_65)










#,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,physical_activity_days,,,,,,,,,,,,,,,,,,,,,,#

#### physical_activity_days_18_29
physical_activity_days_18_29=c()

for (i in seq(nrow(df))) {
  
  if(df$age[i]>=18&df$age[i]<=29){
    physical_activity_days_18_29=append(physical_activity_days_18_29,df$physical_activity_days[i])
  }
}

mean(physical_activity_days_18_29)
median(physical_activity_days_18_29)
sd(physical_activity_days_18_29)
max(physical_activity_days_18_29)
min(physical_activity_days_18_29)


#### physical_activity_days_30_41
physical_activity_days_30_41=c()

for (i in seq(nrow(df))) {
  
  if(df$age[i]>=30&df$age[i]<=41){
    physical_activity_days_30_41=append(physical_activity_days_30_41,df$physical_activity_days[i])
  }
}

mean(physical_activity_days_30_41)
median(physical_activity_days_30_41)
sd(physical_activity_days_30_41)
max(physical_activity_days_30_41)
min(physical_activity_days_30_41)





#### physical_activity_days_42_53
physical_activity_days_42_53=c()

for (i in seq(nrow(df))) {
  
  if(df$age[i]>=42&df$age[i]<=53){
    physical_activity_days_42_53=append(physical_activity_days_42_53,df$physical_activity_days[i])
  }
}

mean(physical_activity_days_42_53)
median(physical_activity_days_42_53)
sd(physical_activity_days_42_53)
max(physical_activity_days_42_53)
min(physical_activity_days_42_53)



#### physical_activity_days_54_65
physical_activity_days_54_65=c()

for (i in seq(nrow(df))) {
  
  if(df$age[i]>=54&df$age[i]<=65){
    physical_activity_days_54_65=append(physical_activity_days_54_65,df$physical_activity_days[i])
  }
}

mean(physical_activity_days_54_65)
median(physical_activity_days_54_65)
sd(physical_activity_days_54_65)
max(physical_activity_days_54_65)
min(physical_activity_days_54_65)










#,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,depression_score,,,,,,,,,,,,,,,,,,,,,,#

#### depression_score_18_29
depression_score_18_29=c()

for (i in seq(nrow(df))) {
  
  if(df$age[i]>=18&df$age[i]<=29){
    depression_score_18_29=append(depression_score_18_29,df$depression_score[i])
  }
}

mean(depression_score_18_29)
median(depression_score_18_29)
sd(depression_score_18_29)
max(depression_score_18_29)
min(depression_score_18_29)


#### depression_score_30_41
depression_score_30_41=c()

for (i in seq(nrow(df))) {
  
  if(df$age[i]>=30&df$age[i]<=41){
    depression_score_30_41=append(depression_score_30_41,df$depression_score[i])
  }
}

mean(depression_score_30_41)
median(depression_score_30_41)
sd(depression_score_30_41)
max(depression_score_30_41)
min(depression_score_30_41)





#### depression_score_42_53
depression_score_42_53=c()

for (i in seq(nrow(df))) {
  
  if(df$age[i]>=42&df$age[i]<=53){
    depression_score_42_53=append(depression_score_42_53,df$depression_score[i])
  }
}

mean(depression_score_42_53)
median(depression_score_42_53)
sd(depression_score_42_53)
max(depression_score_42_53)
min(depression_score_42_53)



#### depression_score_54_65
depression_score_54_65=c()

for (i in seq(nrow(df))) {
  
  if(df$age[i]>=54&df$age[i]<=65){
    depression_score_54_65=append(depression_score_54_65,df$depression_score[i])
  }
}

mean(depression_score_54_65)
median(depression_score_54_65)
sd(depression_score_54_65)
max(depression_score_54_65)
min(depression_score_54_65)
















#,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,anxiety_score,,,,,,,,,,,,,,,,,,,,,,#

#### anxiety_score_18_29
anxiety_score_18_29=c()

for (i in seq(nrow(df))) {
  
  if(df$age[i]>=18&df$age[i]<=29){
    anxiety_score_18_29=append(anxiety_score_18_29,df$anxiety_score[i])
  }
}

mean(anxiety_score_18_29)
median(anxiety_score_18_29)
sd(anxiety_score_18_29)
max(anxiety_score_18_29)
min(anxiety_score_18_29)


#### anxiety_score_30_41
anxiety_score_30_41=c()

for (i in seq(nrow(df))) {
  
  if(df$age[i]>=30&df$age[i]<=41){
    anxiety_score_30_41=append(anxiety_score_30_41,df$anxiety_score[i])
  }
}

mean(anxiety_score_30_41)
median(anxiety_score_30_41)
sd(anxiety_score_30_41)
max(anxiety_score_30_41)
min(anxiety_score_30_41)





#### anxiety_score_42_53
anxiety_score_42_53=c()

for (i in seq(nrow(df))) {
  
  if(df$age[i]>=42&df$age[i]<=53){
    anxiety_score_42_53=append(anxiety_score_42_53,df$anxiety_score[i])
  }
}

mean(anxiety_score_42_53)
median(anxiety_score_42_53)
sd(anxiety_score_42_53)
max(anxiety_score_42_53)
min(anxiety_score_42_53)



#### anxiety_score_54_65
anxiety_score_54_65=c()

for (i in seq(nrow(df))) {
  
  if(df$age[i]>=54&df$age[i]<=65){
    anxiety_score_54_65=append(anxiety_score_54_65,df$anxiety_score[i])
  }
}

mean(anxiety_score_54_65)
median(anxiety_score_54_65)
sd(anxiety_score_54_65)
max(anxiety_score_54_65)
min(anxiety_score_54_65)











#,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,social_support_score,,,,,,,,,,,,,,,,,,,,,,#

#### social_support_score_18_29
social_support_score_18_29=c()

for (i in seq(nrow(df))) {
  
  if(df$age[i]>=18&df$age[i]<=29){
    social_support_score_18_29=append(social_support_score_18_29,df$social_support_score[i])
  }
}

mean(social_support_score_18_29)
median(social_support_score_18_29)
sd(social_support_score_18_29)
max(social_support_score_18_29)
min(social_support_score_18_29)


#### social_support_score_30_41
social_support_score_30_41=c()

for (i in seq(nrow(df))) {
  
  if(df$age[i]>=30&df$age[i]<=41){
    social_support_score_30_41=append(social_support_score_30_41,df$social_support_score[i])
  }
}

mean(social_support_score_30_41)
median(social_support_score_30_41)
sd(social_support_score_30_41)
max(social_support_score_30_41)
min(social_support_score_30_41)





#### social_support_score_42_53
social_support_score_42_53=c()

for (i in seq(nrow(df))) {
  
  if(df$age[i]>=42&df$age[i]<=53){
    social_support_score_42_53=append(social_support_score_42_53,df$social_support_score[i])
  }
}

mean(social_support_score_42_53)
median(social_support_score_42_53)
sd(social_support_score_42_53)
max(social_support_score_42_53)
min(social_support_score_42_53)



#### social_support_score_54_65
social_support_score_54_65=c()

for (i in seq(nrow(df))) {
  
  if(df$age[i]>=54&df$age[i]<=65){
    social_support_score_54_65=append(social_support_score_54_65,df$social_support_score[i])
  }
}

mean(social_support_score_54_65)
median(social_support_score_54_65)
sd(social_support_score_54_65)
max(social_support_score_54_65)
min(social_support_score_54_65)















#,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,productivity_score,,,,,,,,,,,,,,,,,,,,,,#

#### productivity_score_18_29
productivity_score_18_29=c()

for (i in seq(nrow(df))) {
  
  if(df$age[i]>=18&df$age[i]<=29){
    productivity_score_18_29=append(productivity_score_18_29,df$productivity_score[i])
  }
}

mean(productivity_score_18_29)
median(productivity_score_18_29)
sd(productivity_score_18_29)
max(productivity_score_18_29)
min(productivity_score_18_29)


#### productivity_score_30_41
productivity_score_30_41=c()

for (i in seq(nrow(df))) {
  
  if(df$age[i]>=30&df$age[i]<=41){
    productivity_score_30_41=append(productivity_score_30_41,df$productivity_score[i])
  }
}

mean(productivity_score_30_41)
median(productivity_score_30_41)
sd(productivity_score_30_41)
max(productivity_score_30_41)
min(productivity_score_30_41)





#### productivity_score_42_53
productivity_score_42_53=c()

for (i in seq(nrow(df))) {
  
  if(df$age[i]>=42&df$age[i]<=53){
    productivity_score_42_53=append(productivity_score_42_53,df$productivity_score[i])
  }
}

mean(productivity_score_42_53)
median(productivity_score_42_53)
sd(productivity_score_42_53)
max(productivity_score_42_53)
min(productivity_score_42_53)



#### productivity_score_54_65
productivity_score_54_65=c()

for (i in seq(nrow(df))) {
  
  if(df$age[i]>=54&df$age[i]<=65){
    productivity_score_54_65=append(productivity_score_54_65,df$productivity_score[i])
  }
}

mean(productivity_score_54_65)
median(productivity_score_54_65)
sd(productivity_score_54_65)
max(productivity_score_54_65)
min(productivity_score_54_65)
















#,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,AGE & Mental health situation,,,,,,,,,,,,,,,,,,,,,,#

#### mental_health_history_18_29
mental_health_history_18_29=c()

for (i in seq(nrow(df))) {
  
  if(df$age[i]>=18&df$age[i]<=29){
    mental_health_history_18_29=append(mental_health_history_18_29,df$mental_health_history[i])
  }
}

sum(mental_health_history_18_29 == 'Yes')
sum(mental_health_history_18_29 == 'No')

#### mental_health_history_30_41
mental_health_history_30_41=c()

for (i in seq(nrow(df))) {
  
  if(df$age[i]>=30&df$age[i]<=41){
    mental_health_history_30_41=append(mental_health_history_30_41,df$mental_health_history[i])
  }
}

sum(mental_health_history_30_41 == 'Yes')
sum(mental_health_history_30_41 == 'No')





#### mental_health_history_42_53
mental_health_history_42_53=c()

for (i in seq(nrow(df))) {
  
  if(df$age[i]>=42&df$age[i]<=53){
    mental_health_history_42_53=append(mental_health_history_42_53,df$mental_health_history[i])
  }
}

sum(mental_health_history_42_53 == 'Yes')
sum(mental_health_history_42_53 == 'No')




#### mental_health_history_54_65
mental_health_history_54_65=c()

for (i in seq(nrow(df))) {
  
  if(df$age[i]>=54&df$age[i]<=65){
    mental_health_history_54_65=append(mental_health_history_54_65,df$mental_health_history[i])
  }
}

sum(mental_health_history_54_65 == 'Yes')
sum(mental_health_history_54_65 == 'No')







#,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,Gender & TreatMent,,,,,,,,,,,,,,,,,,,,,,#

#### seeks_treatment_Female
seeks_treatment_Female=c()

for (i in seq(nrow(df))) {
  
  if(df$gender[i]=='Female'){
    seeks_treatment_Female=append(seeks_treatment_Female,df$seeks_treatment[i])
  }
}
seeks_treatment_Female
sum(seeks_treatment_Female == 'Yes')
sum(seeks_treatment_Female == 'No')

#### seeks_treatment_Male
seeks_treatment_Male=c()

for (i in seq(nrow(df))) {
  
  if(df$gender[i]=='Male'){
    seeks_treatment_Male=append(seeks_treatment_Male,df$seeks_treatment[i])
  }
}
seeks_treatment_Male
sum(seeks_treatment_Male == 'Yes')
sum(seeks_treatment_Male == 'No')


#### seeks_treatment_Other
seeks_treatment_Other=c()

for (i in seq(nrow(df))) {
  
  if(df$gender[i]!='Male'& df$gender[i]!='Female'){
    seeks_treatment_Other=append(seeks_treatment_Other,df$seeks_treatment[i])
  }
}
seeks_treatment_Other
sum(seeks_treatment_Other == 'Yes')
sum(seeks_treatment_Other== 'No')






#,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,employment_status & mental_health_risk,,,,,,,,,,,,,,,,,,,,,,#

#### employment_status_Employed
employment_status_Employed=c()

for (i in seq(nrow(df))) {
  
  if(df$employment_status[i]=='Employed'){
    employment_status_Employed=append(employment_status_Employed,df$mental_health_risk[i])
  }
}
employment_status_Employed
sum(employment_status_Employed == 'Low')
sum(employment_status_Employed == 'High')
sum(employment_status_Employed == 'Medium')

#### employment_status_Student
employment_status_Student=c()

for (i in seq(nrow(df))) {
  
  if(df$employment_status[i]=='Student'){
    employment_status_Student=append(employment_status_Student,df$mental_health_risk[i])
  }
}
employment_status_Student
sum(employment_status_Student == 'Low')
sum(employment_status_Student == 'High')
sum(employment_status_Student == 'Medium')


#### employment_status_Unemployed
employment_status_Unemployed=c()

for (i in seq(nrow(df))) {
  
  if(df$employment_status[i]=='Unemployed'){
    employment_status_Unemployed=append(employment_status_Unemployed,df$mental_health_risk[i])
  }
}
employment_status_Unemployed
sum(employment_status_Unemployed == 'Low')
sum(employment_status_Unemployed == 'High')
sum(employment_status_Unemployed == 'Medium')


#### employment_status_Self_employed
employment_status_Self_employed=c()

for (i in seq(nrow(df))) {
  
  if(df$employment_status[i]=='Self-employed'){
    employment_status_Self_employed=append(employment_status_Self_employed,df$mental_health_risk[i])
  }
}
employment_status_Self_employed
sum(employment_status_Self_employed == 'Low')
sum(employment_status_Self_employed == 'High')
sum(employment_status_Self_employed == 'Medium')






#,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,mental_health_history & TreatMent,,,,,,,,,,,,,,,,,,,,,,#

#### seeks_treatment_Mental_yes
seeks_treatment_Mental_yes=c()

for (i in seq(nrow(df))) {
  
  if(df$mental_health_history[i]=='Yes'){
    seeks_treatment_Mental_yes=append(seeks_treatment_Mental_yes,df$seeks_treatment[i])
  }
}
seeks_treatment_Mental_yes
sum(seeks_treatment_Mental_yes == 'Yes')
sum(seeks_treatment_Mental_yes == 'No')

#### seeks_treatment_Mental_no
seeks_treatment_Mental_no=c()

for (i in seq(nrow(df))) {
  
  if(df$mental_health_history[i]=='No'){
    seeks_treatment_Mental_no=append(seeks_treatment_Mental_no,df$seeks_treatment[i])
  }
}
seeks_treatment_Mental_no
sum(seeks_treatment_Mental_no == 'Yes')
sum(seeks_treatment_Mental_no == 'No')




#,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,AGE & mental_health_risk  ,,,,,,,,,,,,,,,,,,,,,,#

#### mental_health_risk_18_29
mental_health_risk_18_29=c()

for (i in seq(nrow(df))) {
  
  if(df$age[i]>=18&df$age[i]<=29){
    mental_health_risk_18_29=append(mental_health_risk_18_29,df$mental_health_risk[i])
  }
}

sum(mental_health_risk_18_29 == 'Low')
sum(mental_health_risk_18_29 == 'High')
sum(mental_health_risk_18_29 == 'Medium')

#### mental_health_risk_30_41
mental_health_risk_30_41=c()

for (i in seq(nrow(df))) {
  
  if(df$age[i]>=30&df$age[i]<=41){
    mental_health_risk_30_41=append(mental_health_risk_30_41,df$mental_health_risk[i])
  }
}

sum(mental_health_risk_30_41 == 'Low')
sum(mental_health_risk_30_41 == 'High')
sum(mental_health_risk_30_41 == 'Medium')





#### mental_health_risk_42_53
mental_health_risk_42_53=c()

for (i in seq(nrow(df))) {
  
  if(df$age[i]>=42&df$age[i]<=53){
    mental_health_risk_42_53=append(mental_health_risk_42_53,df$mental_health_risk[i])
  }
}

sum(mental_health_risk_42_53 == 'Low')
sum(mental_health_risk_42_53 == 'High')
sum(mental_health_risk_42_53 == 'Medium')





#### mental_health_risk_54_65
mental_health_risk_54_65=c()

for (i in seq(nrow(df))) {
  
  if(df$age[i]>=54&df$age[i]<=65){
    mental_health_risk_54_65=append(mental_health_risk_54_65,df$mental_health_risk[i])
  }
}

sum(mental_health_risk_54_65 == 'Low')
sum(mental_health_risk_54_65 == 'High')
sum(mental_health_risk_54_65 == 'Medium')







#,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,employment_status & TreatMent,,,,,,,,,,,,,,,,,,,,,,#

#### employment_status_Employed
employment_status_Employed=c()

for (i in seq(nrow(df))) {
  
  if(df$employment_status[i]=='Employed'){
    employment_status_Employed=append(employment_status_Employed,df$seeks_treatment[i])
  }
}
employment_status_Employed
sum(employment_status_Employed == 'Yes')
sum(employment_status_Employed == 'No')


#### employment_status_Student
employment_status_Student=c()

for (i in seq(nrow(df))) {
  
  if(df$employment_status[i]=='Student'){
    employment_status_Student=append(employment_status_Student,df$seeks_treatment[i])
  }
}
employment_status_Student
sum(employment_status_Student == 'Yes')
sum(employment_status_Student == 'No')


#### employment_status_Unemployed
employment_status_Unemployed=c()

for (i in seq(nrow(df))) {
  
  if(df$employment_status[i]=='Unemployed'){
    employment_status_Unemployed=append(employment_status_Unemployed,df$seeks_treatment[i])
  }
}
employment_status_Unemployed
sum(employment_status_Unemployed == 'Yes')
sum(employment_status_Unemployed == 'No')


#### employment_status_Self_employed
employment_status_Self_employed=c()

for (i in seq(nrow(df))) {
  
  if(df$employment_status[i]=='Self-employed'){
    employment_status_Self_employed=append(employment_status_Self_employed,df$seeks_treatment[i])
  }
}
employment_status_Self_employed
sum(employment_status_Self_employed == 'Yes')
sum(employment_status_Self_employed == 'No')













###############################sleep hours and productivity ##########################################################




#### sleep_hours_3_5
sleep_hours_3_5=c()

for (i in seq(nrow(df))) {
  
  if(df$sleep_hours[i]>=3&df$sleep_hours[i]<=5){
    sleep_hours_3_5=append(sleep_hours_3_5,df$productivity_score[i])
  }
}

mean(sleep_hours_3_5)



#### sleep_hours_5_8
sleep_hours_5_8=c()

for (i in seq(nrow(df))) {
  
  if(df$sleep_hours[i]>=5&df$sleep_hours[i]<=8){
    sleep_hours_5_8=append(sleep_hours_5_8,df$productivity_score[i])
  }
}

mean(sleep_hours_5_8)






#### sleep_hours_8_10
sleep_hours_8_10=c()

for (i in seq(nrow(df))) {
  
  if(df$sleep_hours[i]>=8&df$sleep_hours[i]<=10){
    sleep_hours_8_10=append(sleep_hours_8_10,df$productivity_score[i])
  }
}

mean(sleep_hours_8_10)




###############3plottttt
ggplot(df,aes(x=sleep_hours,y=productivity_score))+geom_point(colour='#46b1e1',size=2.5)+theme_classic()+ylab("productivity")
















###############################stress_level and depression_score ##########################################################




#### stress_level_1_3
stress_level_1_3=c()

for (i in seq(nrow(df))) {
  
  if(df$stress_level[i]>=1&df$stress_level[i]<=3){
    stress_level_1_3=append(stress_level_1_3,df$depression_score[i])
  }
}

mean(stress_level_1_3)



#### stress_level_4_6
stress_level_4_6=c()

for (i in seq(nrow(df))) {
  
  if(df$stress_level[i]>=4&df$stress_level[i]<=6){
    stress_level_4_6=append(stress_level_4_6,df$depression_score[i])
  }
}

mean(stress_level_4_6)






#### stress_level_7_10
stress_level_7_10=c()

for (i in seq(nrow(df))) {
  
  if(df$stress_level[i]>=7&df$stress_level[i]<=10){
    stress_level_7_10=append(stress_level_7_10,df$depression_score[i])
  }
}

mean(stress_level_7_10)









############plottttt


df_summary <- df %>%
  group_by(stress_level) %>%
  summarise(avg_depression = mean(depression_score, na.rm = TRUE))

ggplot(df_summary, aes(x = as.factor(stress_level), y = avg_depression, fill = stress_level)) +
  geom_bar(stat = "identity") +
  scale_fill_gradient(
    low = "lightblue",  
    high = "darkblue"    
  ) +
  theme_minimal() +
  labs(
    title = "Average Depression by Stress Level",
    x = "Stress Level",
    y = "Average Depression Score"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.title = element_text(size = 16, face = "bold")
  )













###############################social_support_score and anxiety_score ##########################################################




#### social_support_score_0_20
social_support_score_0_20=c()

for (i in seq(nrow(df))) {
  
  if(df$social_support_score[i]>=0&df$social_support_score[i]<=20){
    social_support_score_0_20=append(social_support_score_0_20,df$anxiety_score[i])
  }
}

mean(social_support_score_0_20)



#### social_support_score_21_40
social_support_score_21_40=c()

for (i in seq(nrow(df))) {
  
  if(df$social_support_score[i]>=21&df$social_support_score[i]<=40){
    social_support_score_21_40=append(social_support_score_21_40,df$anxiety_score[i])
  }
}

mean(social_support_score_21_40)






#### social_support_score_41_60
social_support_score_41_60=c()

for (i in seq(nrow(df))) {
  
  if(df$social_support_score[i]>=41&df$social_support_score[i]<=60){
    social_support_score_41_60=append(social_support_score_41_60,df$anxiety_score[i])
  }
}

mean(social_support_score_41_60)


#### social_support_score_61_80
social_support_score_61_80=c()

for (i in seq(nrow(df))) {
  
  if(df$social_support_score[i]>=61&df$social_support_score[i]<=80){
    social_support_score_61_80=append(social_support_score_61_80,df$anxiety_score[i])
  }
}

mean(social_support_score_61_80)




#### social_support_score_81_100
social_support_score_81_100=c()

for (i in seq(nrow(df))) {
  
  if(df$social_support_score[i]>=81&df$social_support_score[i]<=100){
    social_support_score_81_100=append(social_support_score_81_100,df$anxiety_score[i])
  }
}

mean(social_support_score_81_100)




#################3plottt
library(ggplot2)
library(dplyr)

df <- df %>%
  mutate(social_support_group = cut(social_support_score,
                                    breaks = seq(0, 100, by = 10),
                                    include.lowest = TRUE))

ggplot(df, aes(x = social_support_group, y = anxiety_score, fill = as.numeric(social_support_group))) +
  geom_violin(trim = FALSE, alpha = 0.8, color = "black") +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 3, fill = "lightsteelblue2") +
  scale_fill_gradient(low = "lightblue", high = "darkblue") +
  theme_minimal(base_size = 14) +
  labs(
    title = "Distribution of Anxiety Score by Social Support Group",
    x = "Social Support Group",
    y = "Anxiety Score",
    fill = "Social Support Level"
  ) +
  theme(
    plot.title = element_text(size = 18, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.title = element_text(face = "bold")
  )



##################################Inferential statistics####################################################
##################################T test###################################################################
#################################sleep_hours and seeks_treatment
set.seed(123)
t.test(sleep_hours ~ seeks_treatment, data=df)


set.seed(1)
dff <- data.frame(x = df$sleep_hours,
                  df$seeks_treatment,
                  group = c(rep("sleep_hours", 1000),
                            rep("seeks_treatment", 1000)))


library(ggplot2)

cols <- c("#72D8FF", "#0f4761")

# Basic density plot in ggplot2
ggplot(dff, aes(x = x, colour = group)) +
  geom_density(lwd = 1.2, linetype = 1) + 
  scale_color_manual(values = cols)+theme_minimal()









#################################anxiety_score and mental_health_history
t.test(anxiety_score ~ mental_health_history, data=df)

set.seed(1)
dff <- data.frame(x = df$anxiety_score,
                  df$mental_health_history,
                  group = c(rep("anxiety_score", 1000),
                            rep("mental_health_history", 1000)))


library(ggplot2)

cols <- c("#72D8FF", "#0f4761")

# Basic density plot in ggplot2
ggplot(dff, aes(x = x, colour = group)) +
  geom_density(lwd = 1.2, linetype = 1) + 
  scale_color_manual(values = cols)+theme_minimal()








#################################productivity_score and seeks_treatment
t.test(productivity_score ~ seeks_treatment, data=df, var.equal=TRUE)


set.seed(1)
dff <- data.frame(x = df$productivity_score,
                  df$seeks_treatment,
                  group = c(rep("productivity_score", 1000),
                            rep("seeks_treatment", 1000)))


library(ggplot2)

cols <- c("#72D8FF", "#0f4761")

# Basic density plot in ggplot2
ggplot(dff, aes(x = x, colour = group)) +
  geom_density(lwd = 1.2, linetype = 1) + 
  scale_color_manual(values = cols)+theme_minimal()












#################################depression_score and mental_health_history
t.test(depression_score ~ mental_health_history, data=df, var.equal=TRUE)




set.seed(1)
dff <- data.frame(x = df$depression_score,
                  df$mental_health_history,
                  group = c(rep("depression_score", 1000),
                            rep("mental_health_history", 1000)))


library(ggplot2)

cols <- c("#72D8FF", "#0f4761")

# Basic density plot in ggplot2
ggplot(dff, aes(x = x, colour = group)) +
  geom_density(lwd = 1.2, linetype = 1) + 
  scale_color_manual(values = cols)+theme_minimal()













#################################depression_score and mental_health_history



#-------------------------------Anova Test----------------------------------
#########################33stress level and gender

stress_level_gender_anova=aov(stress_level~gender,data=df)
summary(stress_level_gender_anova)


ggplot(df,aes(x=gender,y=stress_level,fill=gender))+
  geom_boxplot()+
  geom_jitter(shape=20,color="steelblue",position = position_jitter(0.21))+
  scale_fill_manual(values=c("lightblue","#46b1e1","lightblue","#46b1e1"))
theme_classic()


############################sleep_hours and employment_status
sleep_hours_employment_status_anova=aov(sleep_hours~employment_status,data=df)
summary(sleep_hours_employment_status_anova)


ggplot(df,aes(x=employment_status,y=sleep_hours,fill=employment_status))+
  geom_boxplot()+
  geom_jitter(shape=20,color="steelblue",position = position_jitter(0.21))+
  scale_fill_manual(values=c("lightblue","#46b1e1","lightblue","#46b1e1"))
theme_classic()

############################depression_score and work_environment
depression_score_work_environment_anova=aov(depression_score~work_environment,data=df)
summary(depression_score_work_environment_anova)



ggplot(df,aes(x=work_environment,y=depression_score,fill=work_environment))+
  geom_boxplot()+
  geom_jitter(shape=20,color="steelblue",position = position_jitter(0.21))+
  scale_fill_manual(values=c("lightblue","#46b1e1","lightblue","#46b1e1"))
theme_classic()
########################physical_activity_days and employment_status


physical_activity_days_employment_status_anova=aov(physical_activity_days~employment_status,data=df)
summary(physical_activity_days_employment_status_anova)



ggplot(df,aes(x=employment_status,y=physical_activity_days,fill=employment_status))+
  geom_boxplot()+
  geom_jitter(shape=20,color="steelblue",position = position_jitter(0.21))+
  scale_fill_manual(values=c("lightblue","#46b1e1","lightblue","#46b1e1"))
theme_classic()

######################stress_level and work_environment 


stress_level_work_environment_anova=aov(stress_level~work_environment,data=df)

summary(stress_level_work_environment_anova)


ggplot(df,aes(x=work_environment,y=stress_level,fill=work_environment))+
  geom_boxplot()+
  geom_jitter(shape=20,color="steelblue",position = position_jitter(0.21))+
  scale_fill_manual(values=c("lightblue","#46b1e1","lightblue"))
  theme_classic()



############################depression_score and employment_status 
depression_score_employment_status_anova=aov(depression_score~work_environment,data=df)
summary(depression_score_employment_status_anova)

ggplot(df,aes(x=employment_status,y=depression_score,fill=employment_status))+
  geom_boxplot(alpha=0.1)+
  geom_jitter(shape=20,color="steelblue",position = position_jitter(0.21))+
  scale_fill_manual(values=c("lightblue","#46b1e1","lightblue","#46b1e1"))
theme_classic()



###########################sleep_hours and mental_health_risk 

sleep_hours_mental_health_risk_anova=aov(sleep_hours~mental_health_risk,data=df)
summary(sleep_hours_mental_health_risk_anova)

ggplot(df,aes(x=mental_health_risk,y=sleep_hours,fill=mental_health_risk))+
  geom_boxplot()+
  geom_jitter(shape=20,color="steelblue",position = position_jitter(0.21))+
  scale_fill_manual(values=c("lightblue","#46b1e1","lightblue","#46b1e1"))
theme_classic()








grDevices::colors()














################corrlootion##################_____________

library(tidyverse)
dat = df %>%
  select(-gender, -employment_status, -work_environment, -mental_health_history, -seeks_treatment, -mental_health_risk)
cor(dat)
      
library(corrplot)
corrplot(cor(dat),method = "color",type = "upper")

####################################################################################3

###cor by stress_level and depression_score
cor(df$depression_score, df$anxiety_score, method = "pearson")
ggplot(dat)+aes(x=depression_score,y=anxiety_score)+geom_point(colour="blue")+theme_classic()
plot(df$stress_level,df$productivity_score)
ggplot(dat)+aes(stress_level,depression_score)+
  geom_point(colour="#0f4761")+theme_classic()
###################################################################################




round(cor(dat, use = "complete.obs", method = "pearson"),digits = 2)

# أو استخدام Spearman للبيانات غير الطبيعية
round(cor(dat, use = "complete.obs", method = "spearman"),digits = 2)

library(corrplot)
corrplot(cor(dat, use = "complete.obs"), 
         method = "color", 
         type = "upper")



######################## the new   Inferential statistics  ######################
######################## the T test ######################################
######################## Sleep hours ###############################
t.test(df$sleep_hours,mu=8)


library(ggplot2)

# Density plot
ggplot(df, aes(x = sleep_hours)) +
  geom_density(fill = "#c0e4f4", alpha = 0.4) +   # توزيع البيانات
  geom_vline(xintercept = mean(df$sleep_hours), color = "#155f82", size = 1.2, linetype = "dashed") + # المتوسط العيني
  geom_vline(xintercept = 8, color = "#6e9cb6", size = 1.2, linetype = "dotted") + # القيمة المفترضة (mu=8)
  labs(title = "Density Plot of Sleep Hours",
       x = "Sleep Hours",
       y = "Density") +
  theme_minimal()+
  theme(panel.background = element_rect(fill = "#dff5ff"),
        plot.background = element_rect(fill = "#dff5ff"))    

##################### productivity_score########################33
prod=rnorm(2000,mean (df$productivity_score),sd(df$productivity_score))
t.test(prod,mu=mean(df$productivity_score))
ggplot(df, aes(x = productivity_score)) +
  geom_density(fill = "#c0e4f4", alpha = 0.4) +   # توزيع البيانات
  geom_vline(xintercept = mean(df$productivity_score,2000), color = "#155f82", size = 1.2, linetype = "dashed") + # المتوسط العيني
  geom_vline(xintercept = mean(df$productivity_score), color = "#6e9cb6", size = 1.2, linetype = "dotted") + # القيمة المفترضة (mu=8)
  labs(title = "Density Plot of productivity Score",
       x = "Productivity Score",
       y = "Density") +
  theme_minimal()

####################new anova ###############################3
###### stress and sleep
library(dplyr)
df %>%
mutate(stress_level=factor(df$stress_level,ordered = TRUE))
glimpse(df)
levels(df$stress_level)
df%>%
  group_by(stress_level)%>%
  summarise(
    count_stress=n(),
    mean_sleep=mean(sleep_hours,na.rm=TRUE),
    sd_sleep=sd(sleep_hours,na.rm=TRUE)
  )
anova_one_way=aov(sleep_hours~stress_level,data=df)
summary(anova_one_way)




library(ggplot2)

ggplot(df, aes(x = factor(stress_level), y = sleep_hours)) +
  geom_boxplot(fill = "lightblue") +
  labs(x = "Stress Level", y = "Sleep Hours",
       title = "Sleep Hours by Stress Level") +
  geom_jitter(shape=20,color="#155f82",position = position_jitter(0.21))+
  theme_minimal()

################### stress and socail support

library(dplyr)
df %>%
  mutate(stress_level=factor(df$stress_level,ordered = TRUE))
glimpse(df)
levels(df$stress_level)
df%>%
  group_by(stress_level)%>%
  summarise(
    count_stress=n(),
    mean_social_support_score=mean(social_support_score,na.rm=TRUE),
    sd_social_support_score=sd(social_support_score,na.rm=TRUE)
  )
anova_one_way=aov(social_support_score~stress_level,data=df)
summary(anova_one_way)




library(ggplot2)

ggplot(df, aes(x = factor(stress_level), y = social_support_score)) +
  geom_boxplot(fill = "lightblue") +
  labs(x = "Stress Level", y = "Social Support Score",
       title = "Social Support Score by Stress Level") +
  geom_jitter(shape=20,color="#155f82",position = position_jitter(0.21))+
  theme_minimal()+theme(panel.background = element_rect(fill = "#dff5ff"),
                        plot.background = element_rect(fill = "#dff5ff"))  
############################# phy days and anxiety ##########################3
library(dplyr)
df %>%
  mutate(physical_activity_days=factor(df$physical_activity_days,ordered = TRUE))
glimpse(df)
levels(df$physical_activity_days)
df%>%
  group_by(physical_activity_days)%>%
  summarise(
    count_physical_activity_days=n(),
    mean_anxiety_score=mean(anxiety_score,na.rm=TRUE),
    sd_anxiety_score=sd(anxiety_score,na.rm=TRUE)
  )
anova_one_way=aov(anxiety_score~physical_activity_days,data=df)
summary(anova_one_way)




library(ggplot2)

ggplot(df, aes(x = factor(physical_activity_days), y = anxiety_score)) +
  geom_boxplot(fill = "lightblue") +
  labs(x = "Physical Activity Days", y = "Anxiety Score",
       title = "Anxiety Score by Physical Activity Days") +
  geom_jitter(shape=20,color="#155f82",position = position_jitter(0.21))+
  theme_minimal()

######################### phy days and age #####################
library(dplyr)
df %>%
  mutate(physical_activity_days=factor(df$physical_activity_days,ordered = TRUE))
glimpse(df)
levels(df$physical_activity_days)
df%>%
  group_by(physical_activity_days)%>%
  summarise(
    count_physical_activity_days=n(),
    mean_age=mean(age,na.rm=TRUE),
    sd_age=sd(age,na.rm=TRUE)
  )
anova_one_way=aov(age~physical_activity_days,data=df)
summary(anova_one_way)




library(ggplot2)

ggplot(df, aes(x = factor(physical_activity_days), y = age)) +
  geom_boxplot(fill = "lightblue") +
  labs(x = "Physical Activity Days", y = "Age",
       title = "Age by Physical Activity Days") +
  geom_jitter(shape=20,color="#155f82",position = position_jitter(0.21))+
  theme_minimal()

#################### phy days and depression_score#####################33
library(dplyr)
df %>%
  mutate(physical_activity_days=factor(df$physical_activity_days,ordered = TRUE))
glimpse(df)
levels(df$physical_activity_days)
df%>%
  group_by(physical_activity_days)%>%
  summarise(
    count_physical_activity_days=n(),
    mean_depression_score=mean(depression_score,na.rm=TRUE),
    sd_depression_score=sd(depression_score,na.rm=TRUE)
  )
anova_one_way=aov(depression_score~physical_activity_days,data=df)
summary(anova_one_way)




library(ggplot2)

ggplot(df, aes(x = factor(physical_activity_days), y = depression_score)) +
  geom_boxplot(fill = "lightblue") +
  labs(x = "Physical Activity Days", y = "Depression Score",
       title = "Depression Score by Physical Activity Days") +
  geom_jitter(shape=20,color="#155f82",position = position_jitter(0.21))+
  theme_minimal()



################## chi square #########################
################## mental_health_history and seeks_treatment##############
table(df$mental_health_history,df$seeks_treatment)
chisq.test(df$mental_health_history,df$seeks_treatment,correct = FALSE)


mosaicplot(table(df$mental_health_history, df$seeks_treatment), 
           color = c("lightblue", "#155f82"), 
           main = "Mental Health History vs Treatment Seeking",
           xlab = "Mental Health History", 
           ylab = "Seeks Treatment")

####################### 

table(df$employment_status,df$mental_health_risk)
chisq.test(df$employment_status,df$mental_health_risk,correct = FALSE)


mosaicplot(table(df$employment_status, df$mental_health_risk), 
           color = c("lightblue", "#155f82"), 
           main = "Employment Status vs Mental Health Risk",
           xlab = "Employment Status", 
           ylab = "Mental Health Risk")

##################3 risk and seeks###############
table(df$seeks_treatment,df$mental_health_risk)
chisq.test(df$seeks_treatment,df$mental_health_risk,correct = FALSE)

mosaicplot(table(df$seeks_treatment, df$mental_health_risk), 
           color = c("lightblue", "#155f82"), 
           main = "Seeks Treatment vs Mental Health Risk",
           xlab = "Seeks Treatment", 
           ylab = "Mental Health Risk")


































#,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,employment_status & physical_activity_days,,,,,,,,,,,,,,,,,,,,,,#

#### employment_status_Employed
employment_status_Employed=c()

for (i in seq(nrow(df))) {
  
  if(df$employment_status[i]=='Employed'){
    employment_status_Employed=append(employment_status_Employed,df$physical_activity_days[i])
  }
}
employment_status_Employed
mean(employment_status_Employed)

#### employment_status_Student
employment_status_Student=c()

for (i in seq(nrow(df))) {
  
  if(df$employment_status[i]=='Student'){
    employment_status_Student=append(employment_status_Student,df$physical_activity_days[i])
  }
}
employment_status_Student
mean(employment_status_Student)

#### employment_status_Unemployed
employment_status_Unemployed=c()

for (i in seq(nrow(df))) {
  
  if(df$employment_status[i]=='Unemployed'){
    employment_status_Unemployed=append(employment_status_Unemployed,df$physical_activity_days[i])
  }
}
employment_status_Unemployed
mean(employment_status_Unemployed)

#### employment_status_Self_employed
employment_status_Self_employed=c()

for (i in seq(nrow(df))) {
  
  if(df$employment_status[i]=='Self-employed'){
    employment_status_Self_employed=append(employment_status_Self_employed,df$physical_activity_days[i])
  }
}
employment_status_Self_employed
mean(employment_status_Self_employed)
























