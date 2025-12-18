#To: Sugar Rationing During the First 1000 Days of Life and Lifelong Risk of Heart Failure
#by Haoxian Tang, Xuan Zhang, Jingtao Huang, Xiaojing Chen, Jianan Hong, Hanyuan Lin, Cuihong Tian, Nan Luo, Mengyue Lin, Qinglong Yang, Shiwan Wu, Pan Chen, Jiasheng Wen, Liwen Jiang, Youti Zhang, Yali Wang, Xuerui Tan, Yequn Chen.

library(readr)
library(dplyr)
library(thxR)
library(survival)
library(tidyr)
library(janitor)
library(ggplot2)
library(rstpm2)
library(jskm)


#1. Data collection--------------------------------------------------------------------------

#Exposure

sugar_rationing <- read_csv("E:/sugar_rationing.csv")

sugar_rationing <- sugar_rationing %>%clean_names(case = "mixed")%>%
                   mutate(
                         Participant_ID=as.character(Participant_Id),
                         
                         father_cvd=if_else(multi_str(Illnesses_of_father_Instance_0, c("Heart disease","Stroke")),1,0),
                         mother_cvd=if_else(multi_str(Illnesses_of_mother_Instance_0, c("Heart disease","Stroke")),1,0),
                         
                         father_htp=if_else(multi_str(Illnesses_of_father_Instance_0, c("High blood pressure")),1,0),
                         mother_htp=if_else(multi_str(Illnesses_of_mother_Instance_0, c("High blood pressure")),1,0),
                         
                         father_dm=if_else(multi_str(Illnesses_of_father_Instance_0, c("Diabetes")),1,0),
                         mother_dm=if_else(multi_str(Illnesses_of_mother_Instance_0, c("Diabetes")),1,0),
                         
                         family_cvd=if_else(father_cvd==1|mother_cvd==1,1,0),
                         family_htp=if_else(father_htp==1|mother_htp==1,1,0),
                         family_dm=if_else(father_dm==1|mother_dm==1,1,0),
      
      
                         Race=case_when(
                           Ethnic_background_Instance_0 %in% c("Prefer not to answer","Do not know")~NA,
                           is.na(Ethnic_background_Instance_0)~NA,
                           Ethnic_background_Instance_0 %in% c("White","British","Irish","Any other white background")~"White",
                           TRUE~"Others"
                         ),
      
                         Country=case_when(
                           Country_of_birth_Uk_elsewhere_Instance_0=="England"~"England",
                           Country_of_birth_Uk_elsewhere_Instance_0=="Scotland"~"Scotland",
                           Country_of_birth_Uk_elsewhere_Instance_0=="Wales"~"Wales",
                           TRUE~NA
                         ),
      
                         Comparative_body_size_at_age_10=case_when(
                           Comparative_body_size_at_age_10_Instance_0 %in% c("Prefer not to answer","Do not know")~NA,
                           TRUE~Comparative_body_size_at_age_10_Instance_0
                         ),
      
                         Comparative_height_size_at_age_10=case_when(
                           Comparative_height_size_at_age_10_Instance_0 %in% c("Prefer not to answer","Do not know")~NA,
                           TRUE~Comparative_height_size_at_age_10_Instance_0
                           )
                        )%>%
                mutate(Month_of_birth = case_when(
                          Month_of_birth == "January" ~ 1,
                          Month_of_birth == "February" ~ 2,
                          Month_of_birth == "March" ~ 3,
                          Month_of_birth == "April" ~ 4,
                          Month_of_birth == "May" ~ 5,
                          Month_of_birth == "June" ~ 6,
                          Month_of_birth == "July" ~ 7,
                          Month_of_birth == "August" ~ 8,
                          Month_of_birth == "September" ~ 9,
                          Month_of_birth == "October" ~ 10,
                          Month_of_birth == "November" ~ 11,
                          Month_of_birth == "December" ~ 12
                        ),

                       birth_date=Year_of_birth*100+Month_of_birth,

                      Rationing1=case_when(
                        birth_date >=195110 & birth_date <= 195406 ~"rationed",
                        birth_date >=195407 & birth_date <= 195603 ~"non-rationed"
                      ),
                      
                      Rationing2=case_when(
                        birth_date >=195110 & birth_date <= 195209 ~"in_utero_24", 
                        birth_date >=195210 & birth_date <= 195309 ~"in_utero_12", 
                        birth_date >=195310 & birth_date <= 195406 ~"in_utero", 
                        
                        birth_date >=195407 & birth_date <= 195506 ~"after_9_21", 
                        birth_date >=195507 & birth_date <= 195603 ~"after_21" 
                      ),
                      
                      Rationing3=case_when(
                        birth_date >=195110 & birth_date <= 195203 ~"in_utero_24", 
                        birth_date >=195204 & birth_date <= 195209 ~"in_utero_18",
                        birth_date >=195210 & birth_date <= 195303 ~"in_utero_12", 
                        birth_date >=195304 & birth_date <= 195309 ~"in_utero_6", 
                        birth_date >=195310 & birth_date <= 195406 ~"in_utero", 

                        birth_date >=195407 & birth_date <= 195412 ~"after_9_15",
                        birth_date >=195501 & birth_date <= 195506 ~"after_15_21", 
                        birth_date >=195507 & birth_date <= 195603 ~"after_21" 
                      )

                )



#Outcome

Circulatory <- readxl::read_excel("E:/First_occurrences.xlsx")

Circulatory <- Circulatory %>%clean_names(case = "mixed") %>%
              mutate(Participant_ID=as.character(Participant_Id)
                     )%>%
              multi_join(.,sugar_rationing,by="Participant_ID")%>%

              mutate(outcome_HF=if_else(!is.na(Date_I50_first_reported_heart_failure),1,0),

                     HF_date_YM=format(  
                       lubridate::ymd(Date_I50_first_reported_heart_failure),
                       "%Y-%m"
                     ),

                     Birth_months = Year_of_birth * 12 + Month_of_birth,
                     HF_months = as.numeric(substr(HF_date_YM, 1, 4)) * 12 + as.numeric(substr(HF_date_YM, 6, 7)),
                     HF_time = HF_months - Birth_months, 
                     HF_Age = HF_time / 12 
              )%>%

              mutate(outcome_HF_date=pmin(
                      Date_lost_to_follow_up,
                      as.Date(Date_I50_first_reported_heart_failure, format = "%Y-%m-%d"),
                      as.Date(max(Date_I50_first_reported_heart_failure, na.rm = TRUE), format = "%Y-%m-%d"),
                      na.rm = TRUE
                    ),
                    outcome_HF_date_YM=format(  
                      lubridate::ymd(outcome_HF_date),
                      "%Y-%m"
                    ),
                    outcome_HF_months = as.numeric(substr(outcome_HF_date_YM, 1, 4)) * 12 + as.numeric(substr(outcome_HF_date_YM, 6, 7)),
                    outcome_HF_time = (outcome_HF_months - Birth_months)/12, 
                    
                    Outcome_HF_day_instance0=as.numeric(difftime(outcome_HF_date,Date_of_attending_assessment_centre_Instance_0, units = "days")),
                    
                     )%>%

              dplyr::select(.,Participant_ID,outcome_HF,outcome_HF_time,HF_Age,Outcome_HF_day_instance0)


#Covariates

Baseline_covariates_instance0 <- read_csv("E:/Baseline_covariates_instance0.csv")


Basic_covariates <- Basic_covariates_instance0%>%
                    mutate(
                      Participant_ID=Participant_Id,
                      Townsend_deprivation_index=Townsend_deprivation_index_at_recruitment,
                      Physical_activity_MET=Summed_MET_minutes_per_week_for_all_activity,
                      Smoking_status=if_else(Smoking_status=="Prefer not to answer",NA,Smoking_status),
                      Drinking_status=if_else(Alcohol_drinker_status=="Prefer not to answer",NA,Alcohol_drinker_status),
                      BMI=Body_mass_index_Bmi,
                      
                      DBP1=Diastolic_blood_pressure_automated_reading_Array_0,
                      DBP2=Diastolic_blood_pressure_automated_reading_Array_1,
                      DBP_mean = rowMeans(cbind(DBP1, DBP2), na.rm = TRUE),
                      DBP_mean=if_else(is.nan(DBP_mean),NA,DBP_mean),
                      
                      SBP1=Systolic_blood_pressure_automated_reading_Array_0,
                      SBP2=Systolic_blood_pressure_automated_reading_Array_1,
                      SBP_mean = rowMeans(cbind(SBP1, SBP2), na.rm = TRUE),
                      SBP_mean=if_else(is.nan(SBP_mean),NA,SBP_mean),
                      
                      CVD_history=case_when(
                        is.na(Vascular_heart_problems_diagnosed_by_doctor)~NA,
                        multi_str(Vascular_heart_problems_diagnosed_by_doctor, c("Prefer not to answer"))~NA,
                        multi_str(Vascular_heart_problems_diagnosed_by_doctor, c("Angin","Heart attack","Stroke"))~"Yes",
                        TRUE~"No"
                      ),
                      
                      Hypertension_history=case_when(
                        is.na(Vascular_heart_problems_diagnosed_by_doctor)~NA,
                        multi_str(Vascular_heart_problems_diagnosed_by_doctor, c("Prefer not to answer"))~NA,
                        multi_str(Vascular_heart_problems_diagnosed_by_doctor, c("High blood pressure"))~"Yes",
                        TRUE~"No"
                      ),
                      
                      Diabetes_history=if_else(Diabetes_diagnosed_by_doctor %in% c("Do not know","Prefer not to answer"), NA, Diabetes_diagnosed_by_doctor),
                      
                      Drug_Insulin=case_when(
                        multi_str(Medication_for_cholesterol_blood_pressure_or_diabetes, c("Prefer not to answer","Do not know"))~NA,
                        multi_str(Medication_for_cholesterol_blood_pressure_diabetes_or_take_exogenous_hormones, c("Prefer not to answer","Do not know"))~NA,
                        is.na(Medication_for_cholesterol_blood_pressure_or_diabetes)&is.na(Medication_for_cholesterol_blood_pressure_diabetes_or_take_exogenous_hormones)~NA,
                        is.null(Medication_for_cholesterol_blood_pressure_or_diabetes)&is.null(Medication_for_cholesterol_blood_pressure_diabetes_or_take_exogenous_hormones)~NA,
                        Medication_for_cholesterol_blood_pressure_or_diabetes=="" & Medication_for_cholesterol_blood_pressure_diabetes_or_take_exogenous_hormones =="" ~NA,
                        
                        multi_str(Medication_for_cholesterol_blood_pressure_or_diabetes, c("Insulin"))~"Yes",
                        multi_str(Medication_for_cholesterol_blood_pressure_diabetes_or_take_exogenous_hormones, c("Insulin"))~"Yes",
                        TRUE~"No"
                      ),
                      
                      Drug_BP=case_when(
                        multi_str(Medication_for_cholesterol_blood_pressure_or_diabetes, c("Prefer not to answer","Do not know"))~NA,
                        multi_str(Medication_for_cholesterol_blood_pressure_diabetes_or_take_exogenous_hormones, c("Prefer not to answer","Do not know"))~NA,
                        is.na(Medication_for_cholesterol_blood_pressure_or_diabetes)&is.na(Medication_for_cholesterol_blood_pressure_diabetes_or_take_exogenous_hormones)~NA,
                        is.null(Medication_for_cholesterol_blood_pressure_or_diabetes)&is.null(Medication_for_cholesterol_blood_pressure_diabetes_or_take_exogenous_hormones)~NA,
                        Medication_for_cholesterol_blood_pressure_or_diabetes=="" & Medication_for_cholesterol_blood_pressure_diabetes_or_take_exogenous_hormones =="" ~NA,
                        
                        multi_str(Medication_for_cholesterol_blood_pressure_or_diabetes, c("Blood pressure medication"))~"Yes",
                        multi_str(Medication_for_cholesterol_blood_pressure_diabetes_or_take_exogenous_hormones, c("Blood pressure medication"))~"Yes",
                        TRUE~"No"
                      )
                      
                    )


Blood_count_and_biochemistry_instance0 <- read_csv("E:/Blood_count_and_biochemistry_instance0.csv")

HF_PRS <- read.table("E:/res.best", header=T, sep="", stringsAsFactors=FALSE)
HF_PRS <- mutate(HF_PRS,
                 Participant_ID=as.character(IID))%>%
          quant(.,c("PRS"),Q=3)%>%
          dplyr::select(.,Participant_ID,PRS,PRS_group)


#Merge

mydata <- multi_join(sugar_rationing,Circulatory,Baseline_covariates_instance0,HF_PRS,Blood_count_and_biochemistry_instance0,by="Participant_ID")%>%
          
          mutate(Rationing1 = factor(Rationing1,
                                level=c("non-rationed","rationed")),
                 
                 Rationing2 = factor(Rationing2,
                                     levels = c("after_21","after_9_21","in_utero","in_utero_12","in_utero_24")),
                 
                 Rationing3 = factor(Rationing3,
                                level=c("after_21","after_15_21","after_9_15",    
                                        "in_utero","in_utero_6","in_utero_12","in_utero_18","in_utero_24"))

          )%>%
          
          mutate(Hypertension_history=case_when(
                    Hypertension_history=="Yes"~"Yes",
                    Drug_BP=="Yes"~"Yes",
                    SBP_mean>140~"Yes",
                    DBP_mean>90~"Yes",
                    TRUE~"No"),
            
                Diabetes_history=case_when(
                    Diabetes_history=="Yes"~"Yes",
                    Drug_Insulin=="Yes"~"Yes",
                    Glucose_Instance_0>7~"Yes",
                    Glycated_haemoglobin_Hb_A1c_Instance_0>=48~"Yes", 
                    TRUE~"No")
          )%>%
          
          mutate(
            across(c(Age, Month_of_birth,PRS,outcome_HF_time,outcome_HF,HF_Age), as.numeric),
            across(c(Sex, Race, Rationing1,Rationing2,Rationing3,
                     Sex,Race,Country,family_cvd,family_dm,family_htp,PRS_group), as.factor)
          ) %>%
  
          dplyr::select(.,Participant_ID,Age,
                        
                        Rationing1,Rationing2,Rationing3,
                        outcome_HF_time,outcome_HF,HF_Age,
                        
                        Month_of_birth,Sex,Race,Country,family_cvd,family_htp,family_dm,PRS,PRS_group,
                        
                        Comparative_height_size_at_age_10,
                        Comparative_body_size_at_age_10,
                        
                        Pregnant,
                        Adopted_as_a_child_Instance_0,
                        Part_of_a_multiple_birth_Instance_0,
                        Pregnant,
                        
                        Physical_activity_MET,
                        BMI,
                        Hypertension_history,
                        Townsend_deprivation_index,
                        Diabetes_history,
                        CVD_history,
                        Smoking_status,
                        Drinking_status
                        )%>%
        as.data.frame()


mydata1 <- eatTools::na_omit_selection(mydata,c("Rationing1","Rationing2")) 
mydata1 <- subset(mydata1,Adopted_as_a_child_Instance_0 == "No")  
mydata1 <- subset(mydata1,Part_of_a_multiple_birth_Instance_0 == "No") 
mydata1 <- subset(mydata1,Pregnant=="No"| is.na(Pregnant)|Pregnant=="") 
mydata1 <- subset(mydata1,Country=="England" | Country=="Scotland"| Country=="Wales") 
mydata1 <- eatTools::na_omit_selection(mydata1,c("outcome_HF","outcome_HF_time")) 
mydata1 <- eatTools::na_omit_selection(mydata1,c("Month_of_birth","family_cvd","family_dm","family_htp","Race","Country","Sex","PRS")) 


mydata1$Rationing2_con <- as.numeric(mydata1$Rationing2)
mydata1$Rationing3_con <- as.numeric(mydata1$Rationing3)


#2. Table1----------------------------------------------------------------------------------------------

#table

sss <- mydata1%>%
        mutate(
          across(c(Age, PRS), as.numeric),
          across(c(Sex, Race, Country, family_cvd, family_dm,family_htp,
                   PRS_group,outcome_HF), as.factor)
        ) %>%
        as.data.frame()


table1 <- show_tableone(data=sss,
                        group_var="Rationing1",
                        include_var=c("Age","Sex","Race","Country","family_htp",
                                      "family_dm","family_cvd","PRS_group",
                                      "outcome_HF","HF_Age"),
                        output_file = "C:/Users/admin/Desktop/table1.docx")



#effect size

library(effsize)
library(rcompanion)
library(dplyr)


cont_vars <- c("Age","HF_Age")  
cat_vars <- c("Sex","Race","Country","family_htp",
              "family_dm","family_cvd","PRS_group","outcome_HF") 
group_var <- "Rationing1"

#Cohen's d
cohen_results <- lapply(cont_vars, function(v) {
  df <- sss[!is.na(sss[[v]]) & !is.na(sss[[group_var]]), ]
  d <- cohen.d(df[[v]], df[[group_var]], pooled=TRUE)[["estimate"]]
  data.frame(Variable = v,
             EffectSize = d)
})
cohen_results <- do.call(rbind, cohen_results)


#Cramér's V
cramer_results <- lapply(cat_vars, function(v) {
  tbl <- table(sss[[v]], sss[[group_var]])
  V <- cramerV(tbl)
  data.frame(Variable = v,
             EffectSize = V)
})
cramer_results <- do.call(rbind, cramer_results)

#merge
final_results <- rbind(cohen_results, cramer_results)

csv2desktop(final_results)


#3. Figure2--------------------------------------------------------------------------

library(jskm)

fit <- survfit(Surv(outcome_HF_time,outcome_HF==1)~Rationing1, data=mydata1)

KM1 <- jskm(fit,
           theme = NULL,
           
           xlabs = "Time",
           ylabs = "Cumulaive incidence",
           legend = TRUE,
           ystrataname = "Group",
           legendposition = c(0.15,0.3),
           ystratalabs  = c("Non-rationed","Rationed"),
           
           linecols = "Set1",
           linewidth = 0.75,
           dashed = F,
           ci = F,
           cut.landmark = 45,
           showpercent = F,
           marks = F,    
           
           pval=T,
           pval.size = 4,
           pval.coord=c(10,0.04),
           pval.testname = F,
           
           table =T,
           label.nrisk = "Numbers at risk",
           size.label.nrisk = 10,
           timeby = 5,
           
           xlims = c(0,70),
           ylims = c(0,0.05),
           surv.scale = "default",
           cumhaz = T,
           status.cmprsk = NULL)  


KM1 <- KM1 + theme(
  plot.margin = unit(c(0.5, 0.5, 0.5, 0.5), "cm")  
)

KM1


#ori.data
KM1_ori.data <- summary(fit)

KM1_ori.data <- data.frame(
  time = KM1_ori.data$time,
  n.risk = KM1_ori.data$n.risk,
  n.event = KM1_ori.data$n.event,
  n.censor = KM1_ori.data$n.censor,
  surv = KM1_ori.data$surv,
  std.err = KM1_ori.data$std.err,
  cumhaz = KM1_ori.data$cumhaz,
  std.chaz = KM1_ori.data$std.chaz,
  strata = KM1_ori.data$strata,
  lower = KM1_ori.data$lower,
  upper = KM1_ori.data$upper
)

csv2desktop(KM1_ori.data)

#save
ggsave("Figure2.pdf", KM1, 
       width = 9, height = 6.5, dpi = 300)

ggsave("Figure2.tif", plot = KM1, 
       width = 9, height = 6.5, dpi = 300, units = "in")

ggsave("Figure2.jpeg", plot = KM1, 
       width = 9, height = 6.5, dpi = 300, units = "in")


#4. Table2 & Supplementary Table1--------------------------------------------------------------------------

#cox------------------

#curde
fit1 <- coxph(Surv(outcome_HF_time, outcome_HF) ~ Rationing1, 
              data=mydata1)

fit2 <- coxph(Surv(outcome_HF_time, outcome_HF) ~ Rationing2, 
              data=mydata1)

fit3 <- coxph(Surv(outcome_HF_time, outcome_HF) ~ Rationing3, 
              data=mydata1)

cox_result_crude <- show_model(fit1,fit2,fit3,round = 2)
csv2desktop(cox_result_crude)


#adjust
fit1 <- coxph(Surv(outcome_HF_time, outcome_HF) ~ Rationing1+Month_of_birth+Race+Country+Sex+family_cvd+family_dm+family_htp+PRS,
              data=mydata1)

fit2 <- coxph(Surv(outcome_HF_time, outcome_HF) ~ Rationing2+Month_of_birth+Race+Country+Sex+family_cvd+family_dm+family_htp+PRS, 
              data=mydata1)

fit3 <- coxph(Surv(outcome_HF_time, outcome_HF) ~ Rationing3+Month_of_birth+Race+Country+Sex+family_cvd+family_dm+family_htp+PRS, 
              data=mydata1)

cox_result_adjust <- show_model(fit1,fit2,fit3,round = 2)
csv2desktop(cox_result_adjust)


#flexible parametric survival models-------------

library(rstpm2)

#curde

m1 <- pstpm2(Surv(outcome_HF_time, outcome_HF == 1) ~ Rationing1,
             data = mydata1)  

m2 <- pstpm2(Surv(outcome_HF_time, outcome_HF == 1) ~ Rationing2,
             data = mydata1)

m3 <- pstpm2(Surv(outcome_HF_time, outcome_HF == 1) ~ Rationing3,
             data = mydata1)   

m4 <- pstpm2(Surv(outcome_HF_time, outcome_HF == 1) ~ Rationing2_con,
             data = mydata1)   


rstpm2_result_crude <- as.data.frame(summary(m1)@coef)
rstpm2_result_crude <- tibble::rownames_to_column(rstpm2_result_crude, var = "Group")
rstpm2_result_crude1 <- rstpm2_result_crude[2,]


rstpm2_result_crude <- as.data.frame(summary(m2)@coef)
rstpm2_result_crude <- tibble::rownames_to_column(rstpm2_result_crude, var = "Group")
rstpm2_result_crude2 <- rstpm2_result_crude[2:5,]


rstpm2_result_crude <- as.data.frame(summary(m3)@coef)
rstpm2_result_crude <- tibble::rownames_to_column(rstpm2_result_crude, var = "Group")
rstpm2_result_crude3 <- rstpm2_result_crude[2:8,]


rstpm2_result_crude <- as.data.frame(summary(m4)@coef)
rstpm2_result_crude <- tibble::rownames_to_column(rstpm2_result_crude, var = "Group")
rstpm2_result_crude4 <- rstpm2_result_crude[2,]


rstpm2_result_crude <- bind_rows(rstpm2_result_crude1,rstpm2_result_crude2,rstpm2_result_crude3,rstpm2_result_crude4)%>%
                       mutate(HR=exp(Estimate),
                              CL_up=exp(Estimate+1.96*`Std. Error`),
                              CL_low=exp(Estimate-1.96*`Std. Error`)
                              )

rstpm2_result_crude$HR_CL <- paste(sprintf("%.2f", rstpm2_result_crude$HR), 
                                   "(", sprintf("%.2f", rstpm2_result_crude$CL_low), 
                                   ", ", sprintf("%.2f", rstpm2_result_crude$CL_up), 
                                   ")", sep = "")

rstpm2_result_adjust$P <- paste(sprintf("%.3f", rstpm2_result_adjust$`Pr(z)`))

csv2desktop(rstpm2_result_crude)



#adjust

m1 <- pstpm2(Surv(outcome_HF_time, outcome_HF == 1) ~ Rationing1+Month_of_birth+Race+Country+Sex+family_cvd+family_dm+family_htp+PRS,
             data = mydata1)  

m2 <- pstpm2(Surv(outcome_HF_time, outcome_HF == 1) ~ Rationing2+Month_of_birth+Race+Country+Sex+family_cvd+family_dm+family_htp+PRS,
             data = mydata1)

m3 <- pstpm2(Surv(outcome_HF_time, outcome_HF == 1) ~ Rationing3+Month_of_birth+Race+Country+Sex+family_cvd+family_dm+family_htp+PRS,
             data = mydata1)   

m4 <- pstpm2(Surv(outcome_HF_time, outcome_HF == 1) ~ Rationing2_con+Month_of_birth+Race+Country+Sex+family_cvd+family_dm+family_htp+PRS,
             data = mydata1)   



rstpm2_result_adjust <- as.data.frame(summary(m1)@coef)
rstpm2_result_adjust <- tibble::rownames_to_column(rstpm2_result_adjust, var = "Group")
rstpm2_result_adjust1 <- rstpm2_result_adjust[2,]


rstpm2_result_adjust <- as.data.frame(summary(m2)@coef)
rstpm2_result_adjust <- tibble::rownames_to_column(rstpm2_result_adjust, var = "Group")
rstpm2_result_adjust2 <- rstpm2_result_adjust[2:5,]


rstpm2_result_adjust <- as.data.frame(summary(m3)@coef)
rstpm2_result_adjust <- tibble::rownames_to_column(rstpm2_result_adjust, var = "Group")
rstpm2_result_adjust3 <- rstpm2_result_adjust[2:8,]


rstpm2_result_adjust <- as.data.frame(summary(m4)@coef)
rstpm2_result_adjust <- tibble::rownames_to_column(rstpm2_result_adjust, var = "Group")
rstpm2_result_adjust4 <- rstpm2_result_adjust[2,]


rstpm2_result_adjust <- bind_rows(rstpm2_result_adjust1,rstpm2_result_adjust2,rstpm2_result_adjust3,rstpm2_result_adjust4)%>%
  mutate(HR=exp(Estimate),
         CL_up=exp(Estimate+1.96*`Std. Error`),
         CL_low=exp(Estimate-1.96*`Std. Error`)
  )

rstpm2_result_adjust$HR_CL <- paste(sprintf("%.2f", rstpm2_result_adjust$HR), 
                                   "(", sprintf("%.2f", rstpm2_result_adjust$CL_low), 
                                   ", ", sprintf("%.2f", rstpm2_result_adjust$CL_up), 
                                   ")", sep = "")
rstpm2_result_adjust$P <- paste(sprintf("%.3f", rstpm2_result_adjust$`Pr(z)`))

csv2desktop(rstpm2_result_adjust)


#PAF-------------

paf <- mydata1
paf$Rationing1 <- factor(paf$Rationing1,levels = c("rationed","non-rationed"))

paf$outcome_HF <- as.factor(paf$outcome_HF)
paf$Rationing1 <- as.factor(paf$Rationing1)

des(paf$outcome_HF,paf$Rationing1)

pc <- 523/1553

#cox, Crude----------

fit1 <- coxph(Surv(outcome_HF_time, outcome_HF==1) ~ Rationing1,
              data=paf)

R <- summary(fit1)$coef["Rationing1non-rationed", "exp(coef)"]
se_logR <- summary(fit1)$coef["Rationing1non-rationed", "se(coef)"]

PAF <- pc * (R - 1) / R

derivative <- pc / (R^2)
var_paf <- (derivative^2) * (se_logR^2 * R^2)
se_paf <- sqrt(var_paf)

PAF_lower <- PAF - 1.96 * se_paf
PAF_upper <- PAF + 1.96 * se_paf

PAF_result <- data.frame(
  PAF = round(PAF*100, 2), 
  Lower95CI = round(PAF_lower*100, 2), 
  Upper95CI = round(PAF_upper*100, 2)
)
PAF_result


#cox, adjust-----------------------

fit1 <- coxph(Surv(outcome_HF_time, outcome_HF==1) ~ Rationing1+Month_of_birth+Race+Country+Sex+family_cvd+family_dm+family_htp+PRS,
              data=paf)


R <- summary(fit1)$coef["Rationing1non-rationed", "exp(coef)"]
se_logR <- summary(fit1)$coef["Rationing1non-rationed", "se(coef)"]

PAF <- pc * (R - 1) / R

derivative <- pc / (R^2)
var_paf <- (derivative^2) * (se_logR^2 * R^2)
se_paf <- sqrt(var_paf)

PAF_lower <- PAF - 1.96 * se_paf
PAF_upper <- PAF + 1.96 * se_paf

PAF_result <- data.frame(
  PAF = round(PAF*100, 2), 
  Lower95CI = round(PAF_lower*100, 2), 
  Upper95CI = round(PAF_upper*100, 2)
)
PAF_result


#fpsm, crude-----------------------

m1 <- pstpm2(Surv(outcome_HF_time, outcome_HF == 1) ~ Rationing1,
             data = paf) 

m1_result <- as.data.frame(summary(m1)@coef)
m1_result <- tibble::rownames_to_column(m1_result, var = "Group")
m1_result <- m1_result[2,]

R <- exp(m1_result[,2])
se_logR <- m1_result[,3]

PAF <- pc * (R - 1) / R

derivative <- pc / (R^2)
var_paf <- (derivative^2) * (se_logR^2 * R^2)
se_paf <- sqrt(var_paf)

PAF_lower <- PAF - 1.96 * se_paf
PAF_upper <- PAF + 1.96 * se_paf

PAF_result <- data.frame(
  PAF = round(PAF*100, 2), 
  Lower95CI = round(PAF_lower*100, 2), 
  Upper95CI = round(PAF_upper*100, 2)
)
PAF_result


#fpsm, adjust-----------------------

m1 <- pstpm2(Surv(outcome_HF_time, outcome_HF == 1) ~ Rationing1+Month_of_birth+Race+Country+Sex+family_cvd+family_dm+family_htp+PRS,
             data = paf) 

m1_result <- as.data.frame(summary(m1)@coef)
m1_result <- tibble::rownames_to_column(m1_result, var = "Group")
m1_result <- m1_result[2,]

R <- exp(m1_result[,2])
se_logR <- m1_result[,3]

PAF <- pc * (R - 1) / R

derivative <- pc / (R^2)
var_paf <- (derivative^2) * (se_logR^2 * R^2)
se_paf <- sqrt(var_paf)

PAF_lower <- PAF - 1.96 * se_paf
PAF_upper <- PAF + 1.96 * se_paf

PAF_result <- data.frame(
  PAF = round(PAF*100, 2), 
  Lower95CI = round(PAF_lower*100, 2), 
  Upper95CI = round(PAF_upper*100, 2)
)


PAF_result


#5. Table3-------------------------------------------------------------------------------------

ss <- mutate(mydata1,
             PRS_group=if_else(PRS_group=="Group2","Group1",PRS_group))

ss$PRS_group <- factor(ss$PRS_group,level=c("Group1","Group3"))
ss$Rationing1 <- factor(ss$Rationing1,level=c("rationed","non-rationed"))



library(interactionR)

fit1 <- coxph(Surv(outcome_HF_time, outcome_HF==1) ~ Rationing1*PRS_group+Sex+Month_of_birth+Race+Country+family_cvd+family_dm+family_htp,
              data=ss)

out<- interactionR(fit1,
                   exposure_names =c("Rationing1", "PRS_group"),
                   ci.type ="delta",  
                   ci.level = 0.95,
                   em = F) 

interactionR_table(out) 


#6. Supplementary Table2-------------------------------------------------------------------------------------

m1 <- lm(HF_Age ~ Rationing1,
         data = mydata1)  
m2 <- lm(HF_Age ~ Rationing2,
         data = mydata1)  
m3 <- lm(HF_Age ~ Rationing3,
         data = mydata1)  
m4 <- lm(HF_Age ~ Rationing1+Month_of_birth+Race+Country+Sex+family_cvd+family_dm+family_htp+PRS,
         data = mydata1)  
m5 <- lm(HF_Age ~ Rationing2+Month_of_birth+Race+Country+Sex+family_cvd+family_dm+family_htp+PRS,
         data = mydata1)  
m6 <- lm(HF_Age ~ Rationing3+Month_of_birth+Race+Country+Sex+family_cvd+family_dm+family_htp+PRS,
             data = mydata1)  

HF_Age <- show_model(m1,m2,m3,m4,m5,m6)

csv2desktop(HF_Age)


#7. Supplementary Table3--------------------------------------------------------------------------

library(flexsurv)

m1 <- flexsurvreg(Surv(outcome_HF_time, outcome_HF == 1) ~ Rationing1 + Month_of_birth+Race+Country+Sex+family_cvd+family_dm+family_htp+PRS,
                     data = mydata1, dist = "gompertz")  

m2 <- flexsurvreg(Surv(outcome_HF_time, outcome_HF == 1) ~ Rationing2 + Month_of_birth+Race+Country+Sex+family_cvd+family_dm+family_htp+PRS,
                     data = mydata1, dist = "gompertz")  

m3 <- flexsurvreg(Surv(outcome_HF_time, outcome_HF == 1) ~ Rationing2_con + Month_of_birth+Race+Country+Sex+family_cvd+family_dm+family_htp+PRS,
                  data = mydata1, dist = "gompertz")  

m4 <- flexsurvreg(Surv(outcome_HF_time, outcome_HF == 1) ~ Rationing3 + Month_of_birth+Race+Country+Sex+family_cvd+family_dm+family_htp+PRS,
                  data = mydata1, dist = "gompertz")  

m5 <- flexsurvreg(Surv(outcome_HF_time, outcome_HF == 1) ~ Rationing3_con + Month_of_birth+Race+Country+Sex+family_cvd+family_dm+family_htp+PRS,
                  data = mydata1, dist = "gompertz")  


Gompertz_result_adjust <- as.data.frame(tidy(m1))
Gompertz_result_adjust1 <- Gompertz_result_adjust[3,]


Gompertz_result_adjust <- as.data.frame(tidy(m2))
Gompertz_result_adjust2 <- Gompertz_result_adjust[3:6,]


Gompertz_result_adjust <- as.data.frame(tidy(m3))
Gompertz_result_adjust3 <- Gompertz_result_adjust[3,]


Gompertz_result_adjust <- as.data.frame(tidy(m4))
Gompertz_result_adjust4 <- Gompertz_result_adjust[3:9,]


Gompertz_result_adjust <- as.data.frame(tidy(m5))
Gompertz_result_adjust5 <- Gompertz_result_adjust[3,]



Gompertz_result_adjust <- bind_rows(Gompertz_result_adjust1,Gompertz_result_adjust2,Gompertz_result_adjust3,
                                    Gompertz_result_adjust4,Gompertz_result_adjust5)%>%
  mutate(HR=exp(estimate),
         CL_up=exp(estimate+1.96*std.error),
         CL_low=exp(estimate-1.96*std.error)
  )

Gompertz_result_adjust$HR_CL <- paste(sprintf("%.2f", Gompertz_result_adjust$HR), 
                                    "(", sprintf("%.2f", Gompertz_result_adjust$CL_low), 
                                    ",", sprintf("%.2f", Gompertz_result_adjust$CL_up), 
                                    ")", sep = "")


csv2desktop(Gompertz_result_adjust)



#8. Supplementary Table4--------------------------------------------------------------------------

healthy_lifestyle <- read_csv("E:/healthy_lifestyle.csv")

mydata_bl <-  multi_join(mydata1,healthy_lifestyle,by="Participant_ID",how="left_join")
mydata_bl <- subset(mydata_bl,Outcome_HF_day_instance0>0) 
mydata_bl <- subset(mydata_bl,Outcome_HF_day_instance0>365*2) 

mydata_bl$age_entry <- mydata_bl$Age
mydata_bl$age_exit <- mydata_bl$Age + mydata_bl$Outcome_HF_day_instance0/365.25


#Cox
fit1 <- coxph(Surv(age_entry, age_exit, Outcome_HF) ~ Rationing1 + Month_of_birth + Race + Country + Sex + family_cvd + family_htp + family_dm + PRS +
                   BMI+ Townsend_deprivation_index + Hypertension_history  + Diabetes_history + CVD_history,
                data = mydata_bl)

fit2 <- coxph(Surv(age_entry, age_exit, Outcome_HF) ~ Rationing1 + Month_of_birth + Race + Country + Sex + family_cvd + family_htp + family_dm + PRS +
                BMI+ Townsend_deprivation_index + Hypertension_history  + Diabetes_history + CVD_history+
                health_Diet+Smoking_status+Drinking_status+Physical_activity_MET,
              data = mydata_bl)


fit3 <- coxph(Surv(age_entry, age_exit, Outcome_HF) ~ Rationing1 + Month_of_birth + Race + Country + Sex + family_cvd + family_htp + family_dm + PRS +
                BMI+ Townsend_deprivation_index + Hypertension_history  + Diabetes_history + CVD_history+
                health_Diet+Smoking_status+Drinking_status+Physical_activity_MET+
                Comparative_height_size_at_age_10+Comparative_body_size_at_age_10,
              data = mydata_bl)


fit4 <- coxph(Surv(age_entry, age_exit, Outcome_HF) ~ Rationing2 + Month_of_birth + Race + Country + Sex + family_cvd + family_htp + family_dm + PRS +
                BMI+ Townsend_deprivation_index + Hypertension_history  + Diabetes_history + CVD_history,
              data = mydata_bl)

fit4_trend <- coxph(Surv(age_entry, age_exit, Outcome_HF) ~ Rationing2_con + Month_of_birth + Race + Country + Sex + family_cvd + family_htp + family_dm + PRS +
                BMI+ Townsend_deprivation_index + Hypertension_history  + Diabetes_history + CVD_history,
              data = mydata_bl)

fit5 <- coxph(Surv(age_entry, age_exit, Outcome_HF) ~ Rationing2 + Month_of_birth + Race + Country + Sex + family_cvd + family_htp + family_dm + PRS +
                BMI+ Townsend_deprivation_index + Hypertension_history  + Diabetes_history + CVD_history+
                health_Diet+Smoking_status+Drinking_status+Physical_activity_MET,
              data = mydata_bl)


fit5_trend <- coxph(Surv(age_entry, age_exit, Outcome_HF) ~ Rationing2_con + Month_of_birth + Race + Country + Sex + family_cvd + family_htp + family_dm + PRS +
                BMI+ Townsend_deprivation_index + Hypertension_history  + Diabetes_history + CVD_history+
                health_Diet+Smoking_status+Drinking_status+Physical_activity_MET,
              data = mydata_bl)

fit6 <- coxph(Surv(age_entry, age_exit, Outcome_HF) ~ Rationing2 + Month_of_birth + Race + Country + Sex + family_cvd + family_htp + family_dm + PRS +
                BMI+ Townsend_deprivation_index + Hypertension_history  + Diabetes_history + CVD_history+
                health_Diet+Smoking_status+Drinking_status+Physical_activity_MET+
                Comparative_height_size_at_age_10+Comparative_body_size_at_age_10,
              data = mydata_bl)

fit6_trend <- coxph(Surv(age_entry, age_exit, Outcome_HF) ~ Rationing2_con + Month_of_birth + Race + Country + Sex + family_cvd + family_htp + family_dm + PRS +
                BMI+ Townsend_deprivation_index + Hypertension_history  + Diabetes_history + CVD_history+
                health_Diet+Smoking_status+Drinking_status+Physical_activity_MET+
                Comparative_height_size_at_age_10+Comparative_body_size_at_age_10,
              data = mydata_bl)



fit1_result <- as.data.frame(summary(fit1)$coef)[1,]
fit2_result <- as.data.frame(summary(fit2)$coef)[1,]
fit3_result <- as.data.frame(summary(fit3)$coef)[1,]
fit4_result <- as.data.frame(summary(fit4)$coef)[1:4,]
fit4_trend_result <- as.data.frame(summary(fit4_trend)$coef)[1,]
fit5_result <- as.data.frame(summary(fit5)$coef)[1:4,]
fit5_trend_result <- as.data.frame(summary(fit5_trend)$coef)[1,]
fit6_result <- as.data.frame(summary(fit6)$coef)[1:4,]
fit6_trend_result <- as.data.frame(summary(fit6_trend)$coef)[1,]



fit_result <- bind_rows(fit1_result,fit2_result,fit3_result,fit4_result,fit4_trend_result,fit5_result,fit5_trend_result,fit6_result,fit6_trend_result)%>%
              mutate(HR=exp(coef),
                     CL_up=exp(coef+1.96*`se(coef)`),
                     CL_low=exp(coef-1.96*`se(coef)`)
              )%>%
              tibble::rownames_to_column(., var = "Group")


fit_result$HR_CL <- paste(sprintf("%.2f", fit_result$HR), 
                                    "(", sprintf("%.2f", fit_result$CL_low), 
                                    ", ", sprintf("%.2f", fit_result$CL_up), 
                                    ")", sep = "")
fit_result$P <- paste(sprintf("%.3f", fit_result$`Pr(>|z|)`))


csv2desktop(fit_result)


#9. Supplementary Figure1--------------------------------------------------------------------------

surv_obj <- Surv(time = mydata_bl$age_entry,
                 time2 = mydata_bl$age_exit,
                 event = mydata_bl$Outcome_HF)

fit_km <- survfit(surv_obj ~ Rationing1, data = mydata_bl)
Rationing1 <- mydata_bl$Rationing1

KM2 <- jskm(fit_km,
            theme = NULL,
            xlabs = "Age (years)",
            ylabs = "Cumulative incidence",
            legend = TRUE,
            ystrataname = "Group",
            legendposition = c(0.15, 0.3),
            ystratalabs  = c("Non-rationed", "Rationed"),
            linecols = "Set1",
            linewidth = 0.75,
            dashed = FALSE,
            ci = FALSE,
            cut.landmark = NULL,
            showpercent = FALSE,
            marks = F,           
            table = TRUE,
            label.nrisk = "Numbers at risk",
            size.label.nrisk = 10,
            timeby = 2,
            xlims = c(52, 70),     
            ylims = c(0, 0.05),
            surv.scale = "default",
            cumhaz = TRUE,
            status.cmprsk = NULL
)



KM2 <- KM2 + theme(
  plot.margin = unit(c(0.5, 0.5, 0.5, 0.5), "cm")  
)

KM2


#ori.data
KM2_ori.data <- summary(fit)

KM2_ori.data <- data.frame(
  time = KM2_ori.data$time,
  n.risk = KM2_ori.data$n.risk,
  n.event = KM2_ori.data$n.event,
  n.censor = KM2_ori.data$n.censor,
  surv = KM2_ori.data$surv,
  std.err = KM2_ori.data$std.err,
  cumhaz = KM2_ori.data$cumhaz,
  std.chaz = KM2_ori.data$std.chaz,
  strata = KM2_ori.data$strata,
  lower = KM2_ori.data$lower,
  upper = KM2_ori.data$upper
)

csv2desktop(KM2_ori.data)


#save
ggsave("Figures1.jpeg", plot = KM2, 
       width = 9, height = 6.5, dpi = 300, units = "in")


