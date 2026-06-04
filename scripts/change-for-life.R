# CHANGE FOR LIFE
# by KBW Jan-June 2026
# script for paper on how both childhood cognition and adolescent cognitive change 
# independently matter for life and death in possibly cause-specific ways

#my signs (working in vault not mapping to keyboard): §|~ %>% $ {} [ ]

#check version of R:
R.version.string

library(tidyverse)
library(survival)
library(ggplot2)
library(ragg)
library(haven)
library(tidyr)
library(splines)

#where to put plots
outdir <- "/safe/data/KBW/"
#dev.new()

########CDR ##########

#First do dors, Swedish Cause-of-Death Registry (CDR)

cdr <-read.csv ("/safe/data/RAW_DATA/SOCIALSTYRELSEN/dors.csv")

#create coarse cause groups

u <-toupper (trimws(as.character(cdr$ULORSAK)))
f <- substr(u,1,1)
n3 <-suppressWarnings(as.integer(substr(u,1,3))) #numeric ICD7-9 (works for 4/5digits too)
e3 <-suppressWarnings(as.integer(substr(u,2,4))) #E-codes like E816-> 816
n2 <-suppressWarnings(as.integer(substr(u,2,3))) #ICD10 block like I21 ->21


ext <-(f %in% c("V", "W", "X", "Y")) |   #ICD-10 external
  (f=="E" & !is.na(e3) & e3>=800 & e3<=999) | #ICD7-9 E-codes
  (!is.na(n3) & n3>=800 & n3<=999)#numeric ICD7 (rare)

#I exclude in situ, benign neoplasms, unknown etc cancers (D00-D48 in ICD10, and 210-239 in ICD7-9)
can <- (f=="C") | (!is.na(n3) & n3>=140 &n3<=209) #captures ICD10 C00-97, plus in ICD7-9 140-239

cvd <- (f=="I") |
  (!is.na(n3) & n3>=390 & n3<=459)| #ICD8/9 circulatory
  (!is.na(n3) & n3>=400 & n3<=468)| #ICD7 circulatory
  (!is.na(n3) & n3>=330 & n3<=334) #ICD7 cerebrovascular

rsp <- (f =="J") |
  (!is.na(n3) & n3>=460 & n3<=519)| #ICD8/9 respiratory
  (!is.na(n3) & n3>=470 & n3<=527) #ICD7 respiratory

cdr$cause_group <- "Other"
cdr$cause_group[rsp] <- "Respiratory"
cdr$cause_group[cvd] <- "Cardiovascular"
cdr$cause_group[can] <- "Cancer"
cdr$cause_group[ext] <- "External"
table(cdr$cause_group, useNA="ifany")

#make sure parsing behaves as expected
head(u)
head(n3)
head(f)

#check for median year of death, seems reasonable, 
# CVD is 2017, external is 1994, seems as expected
tapply(cdr$AR, cdr$cause_group, median, na.rm=TRUE)

#now divide external causes
#reuse parsed components
u <-toupper (trimws(as.character(cdr$ULORSAK)))
f <- substr(u,1,1)
n3 <-suppressWarnings(as.integer(substr(u,1,3))) 
e3 <-suppressWarnings(as.integer(substr(u,2,4)))

#external subgroups

#suicide /self-harm
x2 <-suppressWarnings(as.integer(substr(u,2,3)))
n4 <-suppressWarnings(as.integer(substr(u,1,4)))
suicide <-
  (f=="X" & !is.na(x2) & x2>=60 & x2<=84) | #ICD10 x60-X84
  (f=="E" & !is.na(e3) & e3>=950 & e3<=959)| #ICD8-9 suicide E950-E959
  (f=="E" & !is.na(e3) & e3>=970 & e3<=979)| #ICD7 suicide E970-979
  (!is.na(n3) & n3>=970 & n3<=979) #ICD7 numeric suicide


#check, 104 suicides 
table(suicide, useNA="ifany")
#earlier then than for other causes, 
tapply(cdr$AR, suicide, median, na.rm=TRUE)

# Homicide (ICD-10: X85-Y09; ICD-8/9: E960-E969; ICD-7: E980-E985)
homicide <- (f == "X" & !is.na(x2) & x2 >= 85 & x2 <= 99) |
  (f == "Y" & !is.na(x2) & x2 >= 0 & x2 <= 9) |
  (f == "E" & !is.na(e3) & e3 >= 960 & e3 <= 969) |
  (f == "E" & !is.na(e3) & e3 >= 980 & e3 <= 985) |
  (!is.na(n3) & n3 >= 980 & n3 <= 985)


#undetermined intent
#note this is OK, because the homicides in ICD 7 are captured before undetermined logic is applied
#accidents below is defined by set subtraction not by ranges
# Undetermined intent (ICD-10: Y10-Y34; ICD-8/9: E980-E989)
undetermined <- (f == "Y" & !is.na(x2) & x2 >= 10 & x2 <= 34) |
  (f == "E" & !is.na(e3) & e3 >= 980 & e3 <= 989)

#accidents (everything else external)
accident <- ext & !suicide & !homicide & !undetermined

#assign
cdr$cause_group2 <- cdr$cause_group
cdr$cause_group2[accident] <- "Accidental"
cdr$cause_group2[suicide] <- "Suicide"
cdr$cause_group2[homicide] <- "Homicide"
cdr$cause_group2[undetermined] <- "Undetermined"
table(cdr$cause_group, useNA="ifany")

#make intrinsic (cancer, CVD, respiratory, other)

cdr$cause_group3 <-NA

cdr$cause_group3[cdr$cause_group %in% c("Cancer", "Cardiovascular", "Respiratory", "Other")] <- "Intrinsic"

#I think this makes sense re other, don`t want to fraction things too much
#it all adds up
table(cdr$cause_group2, useNA="ifany")
table(cdr$cause_group, useNA="ifany")
table (cdr$cause_group3, useNA="ifany")
#now to make file to join with the UGU, make sure CDR had one row per ID
any(duplicated(cdr$ID))

#check that everyone has DODSDAT, they do
sum(is.na(cdr$DODSDAT))

#but something made DODSDAT not convert properly (noted Jan24th), so there are date conversion NAs
#bad <- is.na(as.Date(as.character(cdr$DODSDAT), "%Y%m%d")) & !is.na(cdr$DODSDAT)
#head(as.character(cdr$DODSDAT [bad]), 20)


########date conversion in CDR failed because some have 00 for DODSDAT on day (the two last digits)
#there are instances that have 2 zeros for day at the end 
#table(nchar(as.character(cdr$DODSDAT[bad])))

#make selection for bringing to UGU later, DODSDAT is YYYYMMDD, I convert to date
cdr_select <-cdr %>%
  mutate(DODSDAT_chr =as.character(DODSDAT), 
         #make vars to flag unknown death dates
         death_month_uknown = substr(DODSDAT_chr, 5, 6) %in% c("00","99"),
         death_day_unknown = substr(DODSDAT_chr, 7,8) %in% c("00","99"),
         #fix month, replace 00 with 01
         DODSDAT_chr = if_else(
           substr(DODSDAT_chr, 5, 6) %in% c("00","99"),
           paste0(substr(DODSDAT_chr, 1,4), "01", substr(DODSDAT_chr, 7, 8)),
           DODSDAT_chr),
         #fix day, replace 00 with 01
         DODSDAT_chr = if_else(
           substr(DODSDAT_chr, 7,8) %in% c("00","99"),
           paste0(substr(DODSDAT_chr, 1,6), "01"),
           DODSDAT_chr),
         death_date =as.Date(as.character(DODSDAT_chr), format = "%Y%m%d"))%>%
  #mutate(death_date =as.Date(as.character(DODSDAT), format = "%Y%m%d"))%>%
  select (ID, death_date, death_day_unknown, death_month_uknown, 
          DODSDAT, cause_group, cause_group2, cause_group3)
#check
cdr_select%>%
  filter(is.na(death_date) & !is.na(DODSDAT))%>%
  select(ID,DODSDAT)

sum(is.na(cdr_select$death_date) & !is.na (cdr$DODSDAT))

#I load FOB1990, as that has education level
#but I don`t think I will use it here because I will focus on young adulthood, could be a descriptive, depends
FOB_1990_data <-read.csv ("/safe/data/RAW_DATA/SCB/FOB/FoB_1990.csv")
#data from 1990 = edu_42 for 1948 and edu_37 for 1953 
select_FOB_1990 <- FOB_1990_data%>%
  mutate (edu_FOB_1990 = UtbNiva)%>%
  select (ID, edu_FOB_1990)
#recode 9 to NA in FOB_1990
select_FOB_1990$edu_FOB_1990[select_FOB_1990$edu_FOB_1990 ==9] <- NA


######### Now load the UGU cohorts#######

#read in ugu1948
library (haven)
ugu1948 <-read_sav ("/safe/data/UGU-raw-SPSS/ugu1948_English_v2.4_2024_11_20_LIFE.sav")
#11945 obs of 386 vars
ugu1948 <-ugu1948%>%
  mutate (ID = as.integer (ugukod) )

#my signs (working in vault not mapping to keyboard): §|~ %>% $ {} [ ]
#sex distribution before registry opt-out: 6118 males (1) and 5827 females
table (ugu1948$RSSEX)

#exclude persons who have opted out from having registry data extracted
#since this script will go online, I cannot eventually list those IDs here
#I run a separate script listing those 24 IDS, 
#the script registry_opt_out.R creates optout_ids
source("/safe/data/KBW/registry_opt_out.R")

#exclude those who have opted out from ugu1948
ugu1948 <-ugu1948%>%
  filter(!ID %in% optout_ids)

#sex distribution after registry opt-out: 6115 males (1) and 5821 females
table (ugu1948$RSSEX)

#recode 9s which is missing to NA in mother father edu in 1948
ugu1948 <- ugu1948 %>%
  mutate(
    RFSUN4 = na_if(RFSUN4, 9),
    RMSUN4   = na_if(RMSUN4, 9)
  )
#make mean parental edu 1948, and use either val if one missing
ugu1948 <- ugu1948 %>%
  mutate(
    parentedu_mean = rowMeans(select(., RFSUN4, RMSUN4), na.rm = TRUE)
  )
#standardize parental edu var 1948, cause guess I better do that within cohort
ugu1948 <- ugu1948%>%
  mutate(
    z_parentedu_mean = as.numeric(scale (parentedu_mean)),
  )
#join own edu in 1990 and standardize it
ugu1948 <- ugu1948%>% 
  left_join(select_FOB_1990, by = "ID")
ugu1948 <- ugu1948%>%
  mutate(
    z_eduFOB1990 = as.numeric(scale (edu_FOB_1990)),
  )

##create birth_date using RSYEAR and RSMONTH
#use the 15th of the months as standard mid-month approximation
ugu1948 <- ugu1948%>%
  mutate(
    birth_month = sprintf("%02d",RSMONTH),
    birth_date = as.Date(paste0(RSYEAR, "-", birth_month, "-15"))
  )

#and make sex into 0 and 1, keeping NA where necessary, so here, 
#the raw var RSSEX uses as in codebook 1 = male, 2 = female,
#then I recode, to keep direction consistent, 0 = male (reference), 1 = female
ugu1948 <-ugu1948%>%
  mutate(
    sex01 =ifelse(RSSEX ==2,1,
                  ifelse(RSSEX ==1,0, NA))
  )

####### Now load ugu1953 and prepare that too ######

#LOAD UGU1953
ugu1953 <-read_sav ("/safe/data/UGU-raw-SPSS/ugu1953_English_v2.3_2024-11-20.sav")
#View(ugu1953)
#9929 obs of 270 vars
ugu1953 <-ugu1953%>%
  mutate (ID = as.integer (ugukod) )
#sex distribution before exclusion: 5021 males and 4906 females in ugu 1953
table (ugu1953$RSSEX)

#exclude opt-out IDs from ugu1953
ugu1953 <-ugu1953%>%
  filter(!ID %in% optout_ids)

#sex distribution after reg opt-out in ugu 1953: 5014 males and 4898 females
table (ugu1953$RSSEX)

#fix parental_edu also with different variables in ugu1953
#recode 0s = no response to NA in father (QS68) and mother (QS69) edu
ugu1953 <- ugu1953 %>%
  mutate(
    QS68 = na_if(QS68, 0),
    QS69   = na_if(QS69, 0)
  )
#make mean parental edu, and use either val if one missing
#note that here, primary school = 1, junior secondary school =2,
#graduated or equivalent = 3, academic degree = 4, 
ugu1953 <- ugu1953 %>%
  mutate(
    parentedu_mean = rowMeans(select(., QS68, QS69), na.rm = TRUE)
  )
# also in 1953, there is relatively little variation in parental education (= low edu)
# so across cohorts, even if a little higher in 1953, as expected. 
table (ugu1948$parentedu_mean) 
table (ugu1953$parentedu_mean) 
#standardize parental edu var within 1953 too then,
ugu1953 <- ugu1953%>%
  mutate(
    z_parentedu_mean = as.numeric(scale (parentedu_mean)),
  )
#join own edu in 1990 and standardize it
ugu1953 <- ugu1953%>% 
  left_join(select_FOB_1990, by = "ID")
ugu1953 <- ugu1953%>%
  mutate(z_eduFOB1990 = as.numeric(scale (edu_FOB_1990)),)
##create birth_date using RSYEAR and RSMONTH
#use the 15th of the months as standard mind-month approximation
ugu1953 <- ugu1953%>%
  mutate(
    birth_month = sprintf("%02d",RSMONTH),
    birth_date = as.Date(paste0(RSYEAR, "-", birth_month, "-15"))
  )

#then recode sex here as well , 0 = male (reference), 1 = female
ugu1953 <-ugu1953%>%
  mutate(
    sex01 =ifelse(RSSEX ==2,1,
                  ifelse(RSSEX ==1,0, NA))
  )

#now I merge and define mortality vars separately for each cohort
#This is how I use my cox vars in these models
end_of_follow_up <-as.Date("2025-11-03") #the date GU got the registry data

#I will start at 18, then we can say among men who survived till 18
#I do this to keep the logic - both level and change for all and meaningful outcomes

#Check how many excluded on death before 18 even though they had conscription data and all
test_ugu1948 <- ugu1948%>%
  left_join(cdr_select, by = "ID")%>%
  mutate(
    death = if_else(is.na(death_date), 0,1),
    exit_date =if_else(death ==1L, death_date, end_of_follow_up),
    start_age = 18,
    stop_age = as.numeric(exit_date -birth_date)/365.25)
#Filter out the early dead to see how many
ugu_1948_early_dead <-test_ugu1948%>%
  filter(stop_age<start_age)%>%
filter(!is.na(TS6IITP) & !is.na(TS6ISTP) & !is.na(TS6IVOTP))%>%
  filter(!is.na(raw_points_testA) 
         & !is.na(raw_points_testB) & !is.na(raw_points_testC) 
         & !is.na(raw_points_testD))%>% 
  filter (sex01 ==0)%>%
  filter(!is.na(parentedu_mean))

#none in ugu1953
test_ugu1953 <- ugu1953%>%
  left_join(cdr_select, by = "ID")%>%
  mutate(
    death = if_else(is.na(death_date), 0,1),
    exit_date =if_else(death ==1L, death_date, end_of_follow_up),
    start_age = 18,
    stop_age = as.numeric(exit_date -birth_date)/365.25)
#Filter out the early dead, none in 1953
ugu_1953_early_dead <-test_ugu1953%>%
    filter(stop_age<start_age)%>%
filter(!is.na(TS6IITP) & !is.na(TS6ISTP) & !is.na(TS6IVOTP))%>%
  filter(!is.na(RPG1) 
         & !is.na(RPG2) & !is.na(RPG3) 
         & !is.na(RPG4))%>% 
         filter (sex01 ==0)%>%
           filter(!is.na(parentedu_mean))

#start_date <-birth_date + years(18)
#start_age <-18
#exit_date =min(death_date, end_of_follow_up)
#stop_age <-as.numeric(exit_date -birth_date/365.25)
#death_date is NA if alive
#note to use stop_age in mortality cox 
ugu1948 <- ugu1948%>%
  left_join(cdr_select, by = "ID")%>%
  mutate(
    death = if_else(is.na(death_date), 0,1),
    exit_date =if_else(death ==1L, death_date, end_of_follow_up),
    start_age = 18,
    stop_age = as.numeric(exit_date -birth_date)/365.25
  )%>%
  filter(stop_age>=start_age) 

ugu1953 <- ugu1953%>%
  left_join(cdr_select, by = "ID")%>%
  mutate(
    death = if_else(is.na(death_date), 0,1),
    exit_date =if_else(death ==1L, death_date, end_of_follow_up),
    start_age = 18,
    stop_age = as.numeric(exit_date -birth_date)/365.25
  )%>%
  filter(stop_age>=start_age) 


######Check on the army scores in rel to child in both cohorts#####

table (ugu1948$death_day_unknown)
table (ugu1953$death_day_unknown)
table (ugu1948$death_month_uknown)
table (ugu1953$death_month_uknown)
#I will call these dataframes model_army_data19**`
#since I will have to rename some vars, so to keep it in mind

#####check if child IQ predicts if they have army scores#####

ugu1948_selectivity <- ugu1948 %>%
  filter (sex01 ==0)%>%
  filter(!is.na(parentedu_mean))%>% #we loose only 3 cases w/ child and army on this
  filter(!is.na(TS6IITP) & !is.na(TS6ISTP) & !is.na(TS6IVOTP))%>%
  mutate(
    complete_army =if_else(
      complete.cases(raw_points_testA,raw_points_testB, 
                     raw_points_testC, raw_points_testD),
    1,0))

table (ugu1948_selectivity$complete_army)

 
model_1948_selectivity_IQ <-glm(complete_army ~ TS6STP,
                   data =ugu1948_selectivity,
                   family = binomial)
summary(model_1948_selectivity_IQ)

ugu1953_selectivity <- ugu1953 %>%
  filter (sex01 ==0)%>%
  filter(!is.na(parentedu_mean))%>% #we loose only 12 cases in 1953 w/ child and army on this
  filter(!is.na(TS6IITP) & !is.na(TS6ISTP) & !is.na(TS6IVOTP))%>%
  mutate(
    complete_army =if_else(
      complete.cases(RPG1,RPG2, 
                     RPG3, RPG4),
      1,0))

table (ugu1953_selectivity$complete_army)

select_1948 <-ugu1948_selectivity%>%
  select(ID,TS6STP,complete_army, parentedu_mean)%>%
  mutate (cohort= "1948")

select_1953 <-ugu1953_selectivity%>%
  select(ID,TS6STP,complete_army, parentedu_mean)%>%
  mutate (cohort= "1953")

ugu4853_selectivity <- bind_rows(select_1948, select_1953)

model_4853_selectivity_IQ <-glm(complete_army ~ TS6STP,
                                data =ugu4853_selectivity,
                                family = binomial)
summary(model_4853_selectivity_IQ)


model_1953_selectivity_IQ <-glm(complete_army ~ TS6STP,
                                data =ugu1953_selectivity,
                                family = binomial)
summary(model_1953_selectivity_IQ)


#########make sure I only use those who have all basic predictors ######

model_army_data1948 <-ugu1948
model_army_data1953 <-ugu1953
#note I will try to add some vars as of March 6th 2026
#these are not all in ugu1953
#ugu1948:
#RFGSOC - father occupation grouped (6 classes, numeric/integer; 0,10,11, 12,13,14)
#RS6ROTJ - route btw home and junior secondary school (1-5, from less tha 20 min to more than 80)
#RS6ROTU - route btw home and upper secondary school

model_army_data1948 <- model_army_data1948%>%
  mutate (RS6ROTU = as.numeric(RS6ROTU))%>%
  mutate (RS6ROTJ = as.numeric(RS6ROTJ))%>%
  mutate (RS6ROTC = as.numeric(RS6ROTC))%>%
  mutate (RS6ROTU = as.numeric(RS6ROTU))

model_army_data1948 <- model_army_data1948 %>%
  select(ID, TS6IITP, TS6ISTP, TS6IVOTP, RSSEX, 
         parentedu_mean, z_parentedu_mean, edu_FOB_1990, z_eduFOB1990,
         RFGSOC, RS6ROTC, RS6ROTJ,RS6ROTU,
         start_age, exit_date, death, death_date, 
         death_day_unknown, death_month_uknown, 
         birth_date, stop_age,
         cause_group, cause_group2, cause_group3,
         raw_points_testA, raw_points_testB, raw_points_testC, raw_points_testD) %>%
  filter(!is.na(RSSEX)) %>%
  filter(!is.na(parentedu_mean)) %>%
  filter(!is.na(TS6IITP) & !is.na(TS6ISTP) & !is.na(TS6IVOTP))%>%
  filter(!is.na(raw_points_testA) & !is.na(raw_points_testB) & !is.na(raw_points_testC) & !is.na(raw_points_testD) )

#for later
model_army_data1948_select <- model_army_data1948 %>%
  select (ID, RFGSOC, RS6ROTC, RS6ROTJ,RS6ROTU)

#subtest correlations for army 1948
cor(model_army_data1948$raw_points_testA, model_army_data1948$raw_points_testB, use = "pairwise.complete.obs")
cor(model_army_data1948$raw_points_testA, model_army_data1948$raw_points_testC, use = "pairwise.complete.obs")
cor(model_army_data1948$raw_points_testA, model_army_data1948$raw_points_testD, use = "pairwise.complete.obs")
cor(model_army_data1948$raw_points_testB, model_army_data1948$raw_points_testC, use = "pairwise.complete.obs")
cor(model_army_data1948$raw_points_testB, model_army_data1948$raw_points_testD, use = "pairwise.complete.obs")
cor(model_army_data1948$raw_points_testC, model_army_data1948$raw_points_testD, use = "pairwise.complete.obs")

#subtest correlations for child 1948
cor(model_army_data1948$TS6IITP, model_army_data1948$TS6ISTP, use = "pairwise.complete.obs")
cor(model_army_data1948$TS6IITP, model_army_data1948$TS6IVOTP, use = "pairwise.complete.obs")
cor(model_army_data1948$TS6IVOTP, model_army_data1948$TS6ISTP, use = "pairwise.complete.obs")

#looks pretty neat!

######make figures with high resolution for paper on child-army-cog#######

#plot the distributions of scores from the subtests
library (ggplot2)
library (tidyr)

model_army_data1948_long <-model_army_data1948%>%
  select (raw_points_testA, raw_points_testB, raw_points_testC, raw_points_testD)%>%
  pivot_longer(everything(), names_to = "Test", values_to = "Score")%>%
  mutate(Test = recode(Test, 
                       "raw_points_testA" = "Logical-Inductive",
                       "raw_points_testB" = "Verbal",
                       "raw_points_testC" = "Spatial",
                       "raw_points_testD" = "Technical"))

#to make sure technical comes last (for better comparison in figure panel to child data)
model_army_data1948_long$Test <-factor(
  model_army_data1948_long$Test,
  levels = c("Logical-Inductive", "Spatial", "Verbal", "Technical")
)

model_child_army_data1948_long <-model_army_data1948%>%
  select (TS6IVOTP, TS6ISTP, TS6IITP)%>%
  pivot_longer(everything(), names_to = "Test", values_to = "Score")%>%
  mutate(Test = recode(Test, 
                       "TS6IVOTP" = "Verbal",
                       "TS6ISTP" = "Spatial",
                       "TS6IITP" = "Inductive"))

#plot

agg_tiff(
  file.path(outdir, "distribution_panel_B_18_ugu1948.tif"),
  width = 7,
  height =5,
  units = "in",
  res = 600,
  compression ="lzw"
)

print(
  ggplot(model_army_data1948_long, aes(x= Score, fill = Test, color =Test))+
    geom_density(alpha = 0.3, size =1)+
    labs(x = "Test score",
         y = "Density",
         title = "Distribution of subtest scores age 18, 1948 cohort")+
    scale_fill_brewer(palette = "Dark2")+
    scale_color_brewer(palette ="Dark2")+
    #to make scale comparable to 1953
    scale_y_continuous(limits =c(0,0.125))+
    theme_minimal(base_size =14)+
    theme(
      panel.grid = element_blank(),
      panel.border =element_blank(),
      axis.line = element_line(),
      plot.title =element_text(size =16, face = "bold")
      
    ))

dev.off()

model_child_army_data1948_long <-model_army_data1948%>%
  select (TS6IVOTP, TS6ISTP, TS6IITP)%>%
  pivot_longer(everything(), names_to = "Test", values_to = "Score")%>%
  mutate(Test = recode(Test, 
                       "TS6IVOTP" = "Verbal",
                       "TS6ISTP" = "Spatial",
                       "TS6IITP" = "Inductive"))


agg_tiff(
  file.path(outdir, "distribution_panel_A_13_ugu1948.tif"),
  width = 7,
  height =5,
  units = "in",
  res = 600,
  compression ="lzw"
)

print(
  ggplot(model_child_army_data1948_long, aes(x= Score, fill = Test, color =Test))+
    geom_density(alpha = 0.3, size =1)+
    labs(x = "Test score",
         y = "Density",
         title = "Distribution of subtest scores age 13, 1948 cohort")+
    scale_fill_brewer(palette = "Dark2")+
    scale_color_brewer(palette ="Dark2")+
    #to make scale comparable to 1953
    scale_y_continuous(limits =c(0,0.06))+
    theme_minimal(base_size =14)+
    theme(
      panel.grid = element_blank(),
      panel.border =element_blank(),
      axis.line = element_line(),
      plot.title =element_text(size =16, face = "bold")
      
    ))

dev.off()


#Now check correlations of child and army scores

#show the subtest correlations
#the highest correlations should be 
#number series (inductive) and test_A (logical-inductive)
cor(model_army_data1948$raw_points_testA, model_army_data1948$TS6IITP, use = "pairwise.complete.obs")
#and verbal (opposites) to test B (verbal ability - concept discrimination, including selecting antonyms)
cor(model_army_data1948$raw_points_testB, model_army_data1948$TS6IVOTP, use = "pairwise.complete.obs")
#and I guess metal folding (visuo-spatial) to test C (paper form board -mental assembly of gemoetric shapes) 
cor(model_army_data1948$raw_points_testC, model_army_data1948$TS6ISTP, use = "pairwise.complete.obs")

#then I would expect lesser for
cor(model_army_data1948$raw_points_testA, model_army_data1948$TS6IVOTP, use = "pairwise.complete.obs")
cor(model_army_data1948$raw_points_testA, model_army_data1948$TS6ISTP, use = "pairwise.complete.obs")
cor(model_army_data1948$raw_points_testB, model_army_data1948$TS6IITP, use = "pairwise.complete.obs")
cor(model_army_data1948$raw_points_testB, model_army_data1948$TS6ISTP, use = "pairwise.complete.obs")
cor(model_army_data1948$raw_points_testC, model_army_data1948$TS6IVOTP, use = "pairwise.complete.obs")
cor(model_army_data1948$raw_points_testC, model_army_data1948$TS6IITP, use = "pairwise.complete.obs")

#show the subtest correlations
cor(model_army_data1948$TS6IITP, model_army_data1948$TS6ISTP, use = "pairwise.complete.obs")
cor(model_army_data1948$TS6IITP, model_army_data1948$TS6IVOTP, use = "pairwise.complete.obs")
cor(model_army_data1948$TS6IVOTP, model_army_data1948$TS6ISTP, use = "pairwise.complete.obs")

########check factors loadings for 1948#####

#my signs: §|~ %>% $ {} ^|[ ,]

#put the four tests into one object
army_tests <- model_army_data1948[, c("raw_points_testA",
                                      "raw_points_testB",
                                      "raw_points_testC",
                                      "raw_points_testD")] 

fa_army <-factanal(army_tests, factors = 1, na.action = na.omit)
#seems a single latent cognitive factors is empirically supported for 1948 army battery
#all 4 loadings are positive, substantial and ordered sensibly
# C-spatial has the more moderate g-loading, D technical intermediate but clear
#variance explained  by one factor about 56%, more than half at least.
fa_army$loadings

#I will fit the child latent factor
child_tests <- model_army_data1948[, c("TS6IITP",
                                       "TS6IVOTP",
                                       "TS6ISTP")] 

fa_child <-factanal(child_tests, factors = 1, na.action = na.omit)
#seems a single latent cognitive factor is empirically supported for 1948 child battery
#all 3 loadings are positive, substantial and ordered sensibly
#TS6ISTP (spatial) has the more moderate g-loading, .58, but still clear
#variance explained  by one factor about 49%, almost half at least.
fa_child$loadings

#I correlate them now, running the factor models with scores
fa_army <-factanal(army_tests, factors = 1, scores = "regression", na.action = na.omit)
fa_child <-factanal(child_tests, factors = 1, scores = "regression", na.action = na.omit)
#extract factor scores
army_g <-fa_army$scores[,1] 
child_g <-fa_child$scores[,1] 

#next, correlate
cor(child_g, army_g, use = "pairwise.complete.obs")

#attach factors scores to dataset
#recreate complete-case index
cc_army <-complete.cases (model_army_data1948[,
                                              c("raw_points_testA",
                                                "raw_points_testB",
                                                "raw_points_testC",
                                                "raw_points_testD")])

model_army_data1948$army_g <- NA
model_army_data1948$army_g[cc_army] <-fa_army$scores[,1]
summary (model_army_data1948$army_g)

cc_child <-complete.cases (model_army_data1948[,
                                               c("TS6IITP",
                                                 "TS6IVOTP",
                                                 "TS6ISTP")])

model_army_data1948$child_g <- NA
model_army_data1948$child_g[cc_child] <-fa_child$scores[,1]
summary (model_army_data1948$child_g)

summary (model_army_data1948$child_g)

#standardize g_scores
#I do this within cohort
model_army_data1948$child_g_z <- as.numeric(scale(model_army_data1948$child_g))
model_army_data1948$army_g_z <- as.numeric(scale(model_army_data1948$army_g))

#restandardize edu
model_army_data1948$parentedu_mean_z <- as.numeric(scale(model_army_data1948$parentedu_mean))
#model_army_data1948$edu_FOB_1990_z <- as.numeric(scale(model_army_data1948$edu_FOB_1990))
#model_army_data1948$edu_FOB_1970_z <- as.numeric(scale(model_army_data1948$edu_FOB_1970))

###### Now prepare ugu_1953 for army  to make equivalent to 1948#####

#the subtests are named RPG1-4 instead of raw_points_test A-D
summary (model_army_data1953$RPG1)

#so I rename them
model_army_data1953 <-model_army_data1953%>%
  rename(raw_points_testA = RPG1,
         raw_points_testB = RPG2,
         raw_points_testC = RPG3,
         raw_points_testD = RPG4)

table (model_army_data1953$raw_points_testA)

########make sure I only use those who have all predictors 1953#######
model_army_data1953 <- model_army_data1953 %>%
  select(ID, TS6IITP, TS6ISTP, TS6IVOTP, RSSEX, 
         parentedu_mean, z_parentedu_mean, edu_FOB_1990, z_eduFOB1990,
         #RFGSOC, #does not exist in 1953, only father occupation at a more fine-grained level
         #RS6ROTC, RS6ROTJ, RS6ROTU,#distance to school vars do not exist in 1953
         start_age, exit_date, death, death_date, birth_date, 
         death_day_unknown, death_month_uknown, stop_age,
         cause_group, cause_group2, cause_group3,
         raw_points_testA, raw_points_testB, raw_points_testC, raw_points_testD) %>%
  filter(!is.na(RSSEX)) %>%
  filter(!is.na(parentedu_mean)) %>%
  filter(!is.na(TS6IITP) & !is.na(TS6ISTP) & !is.na(TS6IVOTP))%>%
  filter(!is.na(raw_points_testA) & !is.na(raw_points_testB) & !is.na(raw_points_testC) & !is.na(raw_points_testD) )

#show the subtest correlations
cor(model_army_data1953$raw_points_testA, model_army_data1953$raw_points_testB, use = "pairwise.complete.obs")
cor(model_army_data1953$raw_points_testA, model_army_data1953$raw_points_testC, use = "pairwise.complete.obs")
cor(model_army_data1953$raw_points_testA, model_army_data1953$raw_points_testD, use = "pairwise.complete.obs")
cor(model_army_data1953$raw_points_testB, model_army_data1953$raw_points_testC, use = "pairwise.complete.obs")
cor(model_army_data1953$raw_points_testB, model_army_data1953$raw_points_testD, use = "pairwise.complete.obs")
cor(model_army_data1953$raw_points_testC, model_army_data1953$raw_points_testD, use = "pairwise.complete.obs")

#show the subtest correlations
cor(model_army_data1953$TS6IITP, model_army_data1953$TS6ISTP, use = "pairwise.complete.obs")
cor(model_army_data1953$TS6IITP, model_army_data1953$TS6IVOTP, use = "pairwise.complete.obs")
cor(model_army_data1953$TS6IVOTP, model_army_data1953$TS6ISTP, use = "pairwise.complete.obs")

#plot the distributions of scores from the subtests for 1953
library (ggplot2)
library (tidyr)

model_army_data1953_long <-model_army_data1953%>%
  select (raw_points_testA, raw_points_testB, raw_points_testC, raw_points_testD)%>%
  pivot_longer(everything(), names_to = "Test", values_to = "Score")%>%
  mutate(Test = recode(Test, 
                       "raw_points_testA" = "Logical-Inductive",
                       "raw_points_testB" = "Verbal",
                       "raw_points_testC" = "Spatial",
                       "raw_points_testD" = "Technical"))

#to make sure technical comes last (for better comparison in figure panel to child data)
model_army_data1953_long$Test <-factor(
  model_army_data1953_long$Test,
  levels = c("Logical-Inductive", "Spatial", "Verbal", "Technical")
)

model_child_army_data1953_long <-model_army_data1953%>%
  select (TS6IVOTP, TS6ISTP, TS6IITP)%>%
  pivot_longer(everything(), names_to = "Test", values_to = "Score")%>%
  mutate(Test = recode(Test, 
                       "TS6IVOTP" = "Verbal",
                       "TS6ISTP" = "Spatial",
                       "TS6IITP" = "Inductive"))

agg_tiff(
  file.path(outdir, "distribution_panel_D_18_ugu1953.tif"),
  width = 7,
  height =5,
  units = "in",
  res = 600,
  compression ="lzw"
)

print(
  ggplot(model_army_data1953_long, aes(x= Score, fill = Test, color =Test))+
    geom_density(alpha = 0.3, size =1)+
    labs(x = "Test score",
         y = "Density",
         title = "Distribution of subtest scores age 18, 1953 cohort")+
    scale_fill_brewer(palette = "Dark2")+
    scale_color_brewer(palette ="Dark2")+
    #to make scale comparable to 1948
    scale_y_continuous(limits =c(0,0.125))+
    theme_minimal(base_size =14)+
    theme(
      panel.grid = element_blank(),
      panel.border =element_blank(),
      axis.line = element_line(),
      plot.title =element_text(size =16, face = "bold")
      
    ))

dev.off()

model_child_army_data1953_long <-model_army_data1953%>%
  select (TS6IVOTP, TS6ISTP, TS6IITP)%>%
  pivot_longer(everything(), names_to = "Test", values_to = "Score")%>%
  mutate(Test = recode(Test, 
                       "TS6IVOTP" = "Verbal",
                       "TS6ISTP" = "Spatial",
                       "TS6IITP" = "Inductive"))


agg_tiff(
  file.path(outdir, "distribution_panel_C_13_ugu1953.tif"),
  width = 7,
  height =5,
  units = "in",
  res = 600,
  compression ="lzw"
)
print(
  ggplot(model_child_army_data1953_long, aes(x= Score, fill = Test, color =Test))+
    geom_density(alpha = 0.3, size =1)+
    labs(x = "Test score",
         y = "Density",
         title = "Distribution of subtest scores age 13, 1953 cohort")+
    scale_fill_brewer(palette = "Dark2")+
    scale_color_brewer(palette ="Dark2")+
    #to make scale comparable to 1948
    scale_y_continuous(limits =c(0,0.06))+
    theme_minimal(base_size =14)+
    theme(
      panel.grid = element_blank(),
      panel.border =element_blank(),
      axis.line = element_line(),
      plot.title =element_text(size =16, face = "bold")
      
    ))

dev.off()

#Now check correlations of child and army scores for 1953 cohort

#subtest correlations
#these higest correlations should be 
#number series (inductive) and test_A (logical-inductive)
cor(model_army_data1953$raw_points_testA, model_army_data1953$TS6IITP, use = "pairwise.complete.obs")
#and verbal (opposites) to test B (verbal ability - concept discrimination, including selecting antonyms)
cor(model_army_data1953$raw_points_testB, model_army_data1953$TS6IVOTP, use = "pairwise.complete.obs")
#and I guess metal folding (visuo-spatial) to test C (paper form board -mental assembly of gemoetric shapes) 
cor(model_army_data1953$raw_points_testC, model_army_data1953$TS6ISTP, use = "pairwise.complete.obs")

#then I would expect lesser
cor(model_army_data1953$raw_points_testA, model_army_data1953$TS6IVOTP, use = "pairwise.complete.obs")
cor(model_army_data1953$raw_points_testA, model_army_data1953$TS6ISTP, use = "pairwise.complete.obs")
cor(model_army_data1953$raw_points_testB, model_army_data1953$TS6IITP, use = "pairwise.complete.obs")
cor(model_army_data1953$raw_points_testB, model_army_data1953$TS6ISTP, use = "pairwise.complete.obs")
cor(model_army_data1953$raw_points_testC, model_army_data1953$TS6IVOTP, use = "pairwise.complete.obs")
cor(model_army_data1953$raw_points_testC, model_army_data1953$TS6IITP, use = "pairwise.complete.obs")

#show the subtest correlations
cor(model_army_data1953$TS6IITP, model_army_data1953$TS6ISTP, use = "pairwise.complete.obs")
cor(model_army_data1953$TS6IITP, model_army_data1953$TS6IVOTP, use = "pairwise.complete.obs")
cor(model_army_data1953$TS6IVOTP, model_army_data1953$TS6ISTP, use = "pairwise.complete.obs")

########check factors loadings for 1953#####

#my signs: §|~ %>% $ {} ^|[ ,]

#put the four tests into one object
army_tests_1953 <- model_army_data1953[, c("raw_points_testA",
                                      "raw_points_testB",
                                      "raw_points_testC",
                                      "raw_points_testD")] 

fa_army_1953 <-factanal(army_tests_1953, factors = 1, na.action = na.omit)
#seems a single latent cognitive factos is empirically supported for 1953 army battery
#all 4 loadings are positive, substantial and ordered sensibly
# C-spatial has the more moderate g-loading, D technical intermediate but clear
#variance explained  by one factor about 56%, like in 1948, and more than half at least.
fa_army_1953$loadings

#I will fit the child latent factor
child_tests_1953 <- model_army_data1953[, c("TS6IITP",
                                       "TS6IVOTP",
                                       "TS6ISTP")] 

fa_child_1953 <-factanal(child_tests_1953, factors = 1, na.action = na.omit)
#seems a single latent cognitive factor is empirically supported for 1953 child battery
#all 3 loadings are positive, substantial and ordered sensibly
# TS6ISTP (spatial) has the more moderate g-loading og .60 
#(better, but almost like in -48 .58,) but still clear, and inductive still best with .76
#variance explained  by one factor about 49%, same as in 1948, almost half at least.
fa_child_1953$loadings

#I correlate them now, running the factor models with scores
fa_army_1953 <-factanal(army_tests_1953, factors = 1, scores = "regression", na.action = na.omit)
fa_child_1953 <-factanal(child_tests_1953, factors = 1, scores = "regression", na.action = na.omit)
#extract factor scores
army_g_1953 <-fa_army_1953$scores[,1] 
child_g_1953 <-fa_child_1953$scores[,1] 

#next, correlate, it is .7666472, 
cor(child_g_1953, army_g_1953, use = "pairwise.complete.obs")
#magically very much like for 1948, which is .7666446! 
cor (child_g, army_g, use = "pairwise.complete.obs" )

#attach factors scores to dataset
#recreate complete-case index
cc_army_1953 <-complete.cases (model_army_data1953[,
                                              c("raw_points_testA",
                                                "raw_points_testB",
                                                "raw_points_testC",
                                                "raw_points_testD")])

model_army_data1953$army_g <- NA
model_army_data1953$army_g[cc_army_1953] <-fa_army_1953$scores[,1]
summary (model_army_data1953$army_g)

cc_child_1953 <-complete.cases (model_army_data1953[,
                                               c("TS6IITP",
                                                 "TS6IVOTP",
                                                 "TS6ISTP")])

model_army_data1953$child_g <- NA
model_army_data1953$child_g[cc_child_1953] <-fa_child_1953$scores[,1]
summary (model_army_data1953$child_g)

#standardize g_scores
model_army_data1953$child_g_z <- as.numeric(scale(model_army_data1953$child_g))
model_army_data1953$army_g_z <- as.numeric(scale(model_army_data1953$army_g))

#restandaridze edu
model_army_data1953$parentedu_mean_z <- as.numeric(scale(model_army_data1953$parentedu_mean))
#model_army_data1953$edu_FOB_1990_z <- as.numeric(scale(model_army_data1953$edu_FOB_1990))

######## I`ve got it! Here`s my analysis strategy! ######

#I will proceed with two approaches
#1) model change in terms of resdualizing army g for child g (and possibly just subtract too), and 
#2) look at casue-specifc pattern, hypothesizing that change to army_g may dominate external/early in adulthood;

#modeling change as residualized relative "gain" - army beyond child, devlopmental divergence in rank

#make a residualized age 18 score, this will be in my main analyis
model_army_data1948$army_g_resid <-resid(lm(army_g_z ~ child_g_z, data = model_army_data1948))


#standardize the resid
model_army_data1948$army_g_resid_z <-as.numeric(scale(model_army_data1948$army_g_resid))

#model

m1948_change <-coxph(Surv(start_age, stop_age, death) ~ child_g_z + army_g_resid,
                     data = model_army_data1948)
summary(m1948_change)

#same model of change for 1953
model_army_data1953$army_g_resid <-resid(lm(army_g_z ~ child_g_z, data = model_army_data1953))

#March22nd try to standardize the resid also in case some would like to see that, and teh difference
model_army_data1953$army_g_resid_z <-as.numeric(scale(model_army_data1953$army_g_resid))

#model
m1953_change <-coxph(Surv(start_age, stop_age, death) ~ child_g_z + army_g_resid,
                     data = model_army_data1953)
summary(m1953_change)


#1948
m1948_change_base <-coxph(Surv(start_age, stop_age, death) ~ child_g_z + army_g_resid,
                          data = model_army_data1948)

#1953
m1953_change_base <-coxph(Surv(start_age, stop_age, death) ~ child_g_z + army_g_resid,
                          data = model_army_data1953)

#check proportional hazards
cox.zph(m1948_change_base)
cox.zph(m1953_change_base)


#my signs: §|~ %>% $ {} [,] 

#knowing how rare young deaths are, I prefer to pool the cohorts now, sanity checking (and not becoming too eager)
#I`ll do this on the cleaned data frames, I`ll just add cohort then, since I need to stratify by that

model_army_data1948$cohort <- "1948"
model_army_data1953$cohort <- "1953"

vars_common <-intersect(names(model_army_data1948), names(model_army_data1953))
vars_common <-union(vars_common, "cohort")

model_army_all <-rbind(
  model_army_data1948[, vars_common],
  model_army_data1953[, vars_common]
)

#check if looks OK, it does
table (model_army_all$cohort)
with(model_army_all, tapply(death, cohort, sum))

#check kept vars
names (model_army_all)

########Here comes result section analyses!########
# Main inferential models: standard Cox only

# pooled sample correlation
cor(model_army_all$child_g_z, model_army_all$army_g_z, use = "pairwise.complete.obs")

# make sure cohort is factor
model_army_all$cohort <- factor(model_army_all$cohort, levels = c("1948", "1953"))

#Create event indicators for all causes used in paper

model_army_all <- model_army_all %>%
  mutate(
    ev_allcause = death,
    ev_cancer = if_else(death == 1 & cause_group == "Cancer", 1L, 0L),
    ev_cvd = if_else(death == 1 & cause_group == "Cardiovascular", 1L, 0L),
    ev_resp = if_else(death == 1 & cause_group == "Respiratory", 1L, 0L),
    ev_external = if_else(death == 1 & cause_group == "External", 1L, 0L),
    ev_other = if_else(death == 1 & cause_group == "Other", 1L, 0L),
    ev2_accidental = if_else(death == 1 & cause_group2 == "Accidental", 1L, 0L),
    ev2_suicide = if_else(death == 1 & cause_group2 == "Suicide", 1L, 0L),
    ev2_homicide = if_else(death == 1 & cause_group2 == "Homicide", 1L, 0L),
    ev2_undetermined = if_else(death == 1 & cause_group2 == "Undetermined", 1L, 0L),
    ev_intrinsic = if_else(death == 1 & cause_group3 == "Intrinsic", 1L, 0L)
  )

# check event counts
colSums(model_army_all[, c(
  "ev_allcause", "ev_cancer", "ev_cvd", "ev_resp",
  "ev_external", "ev_other",
  "ev2_accidental", "ev2_suicide", "ev2_homicide", "ev2_undetermined"
)], na.rm = TRUE)

######## Standard Cox models for main claims ###########

# all-cause main models
m_4853_child_only <- coxph(
  Surv(start_age, stop_age, ev_allcause) ~ child_g_z + strata(cohort),
  data = model_army_all
)
summary(m_4853_child_only)

m_4853_army_only <- coxph(
  Surv(start_age, stop_age, ev_allcause) ~ army_g_z + strata(cohort),
  data = model_army_all
)
summary(m_4853_army_only)

m_4853_army_resid_only <- coxph(
  Surv(start_age, stop_age, ev_allcause) ~ army_g_resid + strata(cohort),
  data = model_army_all
)
summary(m_4853_army_resid_only)

zph <-cox.zph(m_4853_army_resid_only)
print(zph)
plot(zph)

m_4853_child_army <- coxph(
  Surv(start_age, stop_age, ev_allcause) ~ child_g_z + army_g_z + strata(cohort),
  data = model_army_all
)
summary(m_4853_child_army)

m_4853_child_army_paredu <- coxph(
  Surv(start_age, stop_age, ev_allcause) ~ child_g_z + army_g_z + z_parentedu_mean + strata(cohort),
  data = model_army_all
)
summary(m_4853_child_army_paredu)


m_4853_child_armyresid_pedu <- coxph(
  Surv(start_age, stop_age, ev_allcause) ~ child_g_z + army_g_resid + z_parentedu_mean + strata(cohort),
  data = model_army_all
)
summary(m_4853_child_armyresid_pedu)

zph <-cox.zph(m_4853_child_armyresid_pedu)
print(zph)
plot(zph)


m_4853_child_armyresid_pedu_acc <- coxph(
  Surv(start_age, stop_age, ev2_accidental) ~ child_g_z + army_g_resid + z_parentedu_mean + strata(cohort),
  data = model_army_all
)
summary(m_4853_child_armyresid_pedu_acc)

zph <-cox.zph(m_4853_child_armyresid_pedu_acc)
print(zph)
plot(zph)


######### sensitivity analysis here on delta_g #########

#I was thinking of delta but changed my mind
#now someone says he wants that anyway, 
#OK to test different things, but some may say this mixes 
#true changes with baseline level effects and measurement error, being mechanically correlated with baseline
#unless reliability structure is optimal (like across tests, I mean)
#the criticisms they refer to in e.g. the Glymour et al paper don`t necessarily apply here
#we have an extremely reliable outcome (mortality), and we don`t measure change-change
#plus the scores are independently predictive themselves, w/o any tinkering
#and I don`t see how delta really answers to the concerns of Glymour et al either
#anyway, for transparency:

#make delta_g
model_army_all <-model_army_all%>%
  dplyr::mutate(delta_g = army_g_z -child_g_z)

#standardize that too within cohort, so effect sizes are comparable per SD
model_army_all <-model_army_all%>%
  dplyr::group_by(cohort)%>%
  dplyr::mutate(delta_g_z = as.numeric(scale(delta_g)))%>%
  dplyr::ungroup()

#make simple models first to show for comparison
#fit the models
m_4853_child_army <-coxph(
  Surv(start_age, stop_age, death) ~ 
    child_g_z + 
    army_g_z + 
    strata(cohort),
  data = model_army_all,
  weights = NULL)

summary(m_4853_child_army)

#compare too

m_4853_child_armyresid <-coxph(
  Surv(start_age, stop_age, death) ~ 
    child_g_z + 
    army_g_resid_z + 
    strata(cohort),
  data = model_army_all,
  weights = NULL)

summary(m_4853_child_armyresid)

#as I thought, the delta score leaves the child level with more of the variance
#that is likely because the delta score has variance still in child score
#unlike residuals, per definition
#but results are qualitatively in same direction, of course
#I don`t think we have to show these delta analyses, 
#but we have it in SI especially if others want, 
#as long as it does not look like fishing, there is none
m_4853_child_armydelta <-coxph(
  Surv(start_age, stop_age, death) ~ 
    child_g_z + 
    delta_g_z + 
    strata(cohort),
  data = model_army_all,
  weights = NULL)

summary(m_4853_child_armydelta)

m_4853_child_armydelta_unst <-coxph(
  Surv(start_age, stop_age, death) ~ 
    child_g_z + 
    delta_g + 
    strata(cohort),
  data = model_army_all,
  weights = NULL)

summary(m_4853_child_armydelta_unst)


###only army delta####
m_4853_armydelta_z <-coxph(
  Surv(start_age, stop_age, death) ~ 
    delta_g_z + 
    strata(cohort),
  data = model_army_all,
  weights = NULL)

summary(m_4853_armydelta_z)

m_4853_armydelta <-coxph(
  Surv(start_age, stop_age, death) ~ 
    delta_g + 
    strata(cohort),
  data = model_army_all,
  weights = NULL)

summary(m_4853_armydelta)

#only army resid

m_4853_armyresid_only <-coxph(
  Surv(start_age, stop_age, death) ~ 
    army_g_resid + 
    strata(cohort),
  data = model_army_all,
  weights = NULL)

summary(m_4853_armyresid_only)


tapply (model_army_all$stop_age, model_army_all$cause_group, summary)


summary(model_army_all$death)

#####with army_g_resid_z, just checking, will not report this######

m_4853_child_armyresid_z <- coxph(
  Surv(start_age, stop_age, ev_allcause) ~ child_g_z + army_g_resid_z + strata(cohort),
  data = model_army_all
)
summary(m_4853_child_armyresid_z)

m_4853_child_armyresid_pedu_z <- coxph(
  Surv(start_age, stop_age, ev_allcause) ~ child_g_z + army_g_resid_z + z_parentedu_mean + strata(cohort),
  data = model_army_all
)
summary(m_4853_child_armyresid_pedu_z)



########Helper functions for extracting Cox results#######

extract_joint_cox <- function(model, cause_label, n_deaths) {
  s <- summary(model)
  co <- as.data.frame(s$coefficients)
  ci <- as.data.frame(s$conf.int)
  
  keep <- rownames(co) %in% c("child_g_z", "army_g_resid", "army_g_resid_z", "z_parentedu_mean")
  
  out <- data.frame(
    cause = cause_label,
    deaths = n_deaths,
    term = rownames(co)[keep],
    beta = co$coef[keep],
    HR = ci$`exp(coef)`[keep],
    lower = ci$`lower .95`[keep],
    upper = ci$`upper .95`[keep],
    p = co$`Pr(>|z|)`[keep],
    row.names = NULL
  )
  
  out
}

fmt_p <- function(p) {
  ifelse(is.na(p), NA,
         ifelse(p < 0.001, "<0.001", sprintf("%.3f", p)))
}


#Cause-specific Cox models (main cause comparison)

cause_specs <- list(
  list(var = "death", label = "All-cause"),
  list(var = "ev_intrinsic", label = "Intrinsic"),
  list(var = "ev_cancer", label = "Cancer"),
  list(var = "ev_cvd", label = "Cardiovascular"),
  list(var = "ev_resp", label = "Respiratory"),
  list(var = "ev_external", label = "External"),
  list(var = "ev_other", label = "Other"),
  list(var = "ev2_accidental", label = "Accidental"),
  list(var = "ev2_suicide", label = "Suicide")
  #comment out homicide and undetermined if need-be
  #,
  #list(var = "ev2_homicide", label = "Homicide"),
  #list(var = "ev2_undetermined", label = "Undetermined")
)

cause_results <- list()
cause_models <- list()

for (i in seq_along(cause_specs)) {
  
  ev_var <- cause_specs[[i]]$var
  lab <- cause_specs[[i]]$label
  ndeaths <- sum(model_army_all[[ev_var]] == 1, na.rm = TRUE)
  
  fit <- coxph(
    as.formula(
      paste0("Surv(start_age, stop_age, ", ev_var, ") ~ child_g_z + army_g_resid + z_parentedu_mean + strata(cohort)")
    ),
    data = model_army_all
  )
  
  cause_models[[lab]] <- fit
  cause_results[[lab]] <- extract_joint_cox(fit, lab, ndeaths)
}

tab_causes_joint <- bind_rows(cause_results)
tab_causes_joint

####Table for resid_z will not use#####

for (i in seq_along(cause_specs)) {
  
  ev_var <- cause_specs[[i]]$var
  lab <- cause_specs[[i]]$label
  ndeaths <- sum(model_army_all[[ev_var]] == 1, na.rm = TRUE)
  
fit_z <- coxph(
  as.formula(
    paste0("Surv(start_age, stop_age, ", ev_var, ") ~ child_g_z + army_g_resid_z + z_parentedu_mean + strata(cohort)")
  ),
  data = model_army_all
)

cause_models[[lab]] <- fit_z
cause_results[[lab]] <- extract_joint_cox(fit_z, lab, ndeaths)
}

tab_causes_joint_z <- bind_rows(cause_results)
tab_causes_joint_z

# write a compact table object for export later?
tab_causes_joint_clean <- tab_causes_joint %>%
  mutate(
    Predictor = recode(term,
                       child_g_z = "Childhood cognitive level",
                       army_g_resid = "Adolescent cognitive change",
                       z_parentedu_mean = "Parental education"),
    HR_CI = paste0(sprintf("%.2f", HR), " (",
                   sprintf("%.2f", lower), "\u2013",
                   sprintf("%.2f", upper), ")"),
    p_fmt = fmt_p(p)
  ) %>%
  select(cause, deaths, Predictor, HR_CI, p_fmt)

tab_causes_joint_clean

##### compact table object for possible export later, army_g_resid_z, will not use
tab_causes_joint_clean_z <- tab_causes_joint_z %>%
  mutate(
    Predictor = recode(term,
                       child_g_z = "Childhood cognitive level",
                       army_g_resid_z = "Adolescent cognitive change",
                       z_parentedu_mean = "Parental education"),
    HR_CI = paste0(sprintf("%.2f", HR), " (",
                   sprintf("%.2f", lower), "\u2013",
                   sprintf("%.2f", upper), ")"),
    p_fmt = fmt_p(p)
  ) %>%
  select(cause, deaths, Predictor, HR_CI, p_fmt)

tab_causes_joint_clean_z


######## Figure 1, all-cause forest plot#######

HRs <- exp(coef(m_4853_child_armyresid_pedu))
CIs <- exp(confint.default(m_4853_child_armyresid_pedu))

plot_df <- data.frame(
  Predictor = c("Childhood cognitive level", "Adolescent cognitive change", "Parental education"),
  HR = HRs,
  CI_low = CIs[,1],
  CI_high = CIs[,2]
)

plot_df$Predictor <- factor(
  plot_df$Predictor,
  levels = c("Parental education", "Adolescent cognitive change", "Childhood cognitive level")
)

plot_df$Type <- factor(
  c("Cognitive", "Cognitive", "Covariate"),
  levels = c("Cognitive", "Covariate")
)

agg_tiff(
  file.path(outdir, "Figure_1_allcause_forest_600_dpi.tif"),
  width = 7,
  height = 5,
  units = "in",
  res = 600,
  compression = "lzw"
)

print(
  ggplot(plot_df, aes(x = Predictor, y = HR, color = Type)) +
    geom_point(size = 3) +
    geom_errorbar(aes(ymin = CI_low, ymax = CI_high), width = 0.08, linewidth = 0.8) +
    geom_hline(yintercept = 1, linetype = "dashed") +
    coord_flip() +
    theme_classic(base_size = 18) +
    scale_color_manual(values = c("Covariate" = "#1f77b4", "Cognitive" = "#d62728")) +
    labs(
      title = "All-cause mortality: independent associations 
      of childhood level and adolescent change",
      x = "",
      y = "Hazard ratio (per 1 SD)",
      color = ""
      #+theme(
      #  legend.position = c(0),
      #  legend.justification = c(0,1),
      #  legend.box.just ="left")+
      #  guides(clor = guide_legend(nrow =1))
      +theme(plot.title.poistion ="plot",
        plot.title = element_text(hjust = -0.8))
    )
    )


dev.off()

######## Supp Figure? All-cause forest plot army_g_resid_z#######

HRs <- exp(coef(m_4853_child_armyresid_pedu_z))
CIs <- exp(confint.default(m_4853_child_armyresid_pedu_z))

plot_df <- data.frame(
  Predictor = c("Childhood cognitive level", "Adolescent cognitive change", "Parental education"),
  HR = HRs,
  CI_low = CIs[,1],
  CI_high = CIs[,2]
)

plot_df$Predictor <- factor(
  plot_df$Predictor,
  levels = c("Parental education", "Adolescent cognitive change", "Childhood cognitive level")
)

plot_df$Type <- factor(
  c("Cognitive", "Cognitive", "Covariate"),
  levels = c("Cognitive", "Covariate")
)

agg_tiff(
  file.path(outdir, "Figure_S1_allcause_forest_600_dpi.tif"),
  width = 7,
  height = 5,
  units = "in",
  res = 600,
  compression = "lzw"
)

print(
  ggplot(plot_df, aes(x = Predictor, y = HR, color = Type)) +
    geom_point(size = 3) +
    geom_errorbar(aes(ymin = CI_low, ymax = CI_high), width = 0.08, linewidth = 0.8) +
    geom_hline(yintercept = 1, linetype = "dashed") +
    coord_flip() +
    theme_classic(base_size = 18) +
    scale_color_manual(values = c("Covariate" = "#1f77b4", "Cognitive" = "#d62728")) +
    labs(
      title = "All-cause mortality: independent associations 
of childhood level and adolescent change",
      x = "",
      y = "Hazard ratio (per 1 SD)",
      color = ""
      +theme(
        legend.position = c(0),
        legend.justification = c(0,1),
        legend.box.just ="left")+
        guides(clor = guide_legend(nrow =1))
    )
)


dev.off()

####### Figure 2: cause-specific comparison of level vs change######

fig2_df <- tab_causes_joint %>%
  filter(term %in% c("child_g_z", "army_g_resid")) %>%
  mutate(
    Predictor = recode(term,
                       child_g_z = "Childhood cognitive level",
                       army_g_resid = "Adolescent cognitive change")
  )

fig2_df$cause <- factor(
  fig2_df$cause,
  levels = c("Suicide", "Accidental","External","Other", "Respiratory", "Cardiovascular", "Cancer", "Intrinsic", "All-cause"
             #Comment out homicide and undetermined if need-be
             #, "Homicide", "Undetermined"
             )
)

agg_tiff(
  file.path(outdir, "Figure_2_cause_comparison_600_dpi.tif"),
  width = 8,
  height = 6.5,
  units = "in",
  res = 600,
  compression = "lzw"
)

print(
  ggplot(fig2_df, aes(x = cause, y = HR, ymin = lower, ymax = upper, color = Predictor)) +
    geom_pointrange(
      position = position_dodge(width = 0.45),
      linewidth = 0.7
    ) +
    geom_hline(yintercept = 1, linetype = "dashed") +
    scale_y_log10() +
    coord_flip() +
    theme_classic(base_size = 15) +
    labs(
      title = "Cause-specific mortality: childhood cognitive level 
versus adolescent cognitive change",
      x = "",
      y = "Hazard ratio (log scale, per 1 SD)",
      color = ""
    )
)

dev.off()

####### Figure Supp? cause-specific comparison of level vs change with resiz_z######

figS2_df <- tab_causes_joint_z %>%
  filter(term %in% c("child_g_z", "army_g_resid_z")) %>%
  mutate(
    Predictor = recode(term,
                       child_g_z = "Childhood cognitive level",
                       army_g_resid_z = "Adolescent cognitive change")
  )

figS2_df$cause <- factor(
  figS2_df$cause,
  levels = c("Cancer", "Cardiovascular", "Respiratory",  "Other", "External", "Accidental", "Suicide"
             #comment out homicide and undetermined if need-be
             #, "Homicide", "Undetermined"
             )
)

agg_tiff(
  file.path(outdir, "Figure_S2_cause_comparison_600_dpi.tif"),
  width = 8,
  height = 6.5,
  units = "in",
  res = 600,
  compression = "lzw"
)

print(
  ggplot(figS2_df, aes(x = cause, y = HR, ymin = lower, ymax = upper, color = Predictor)) +
    geom_pointrange(
      position = position_dodge(width = 0.45),
      linewidth = 0.7
    ) +
    geom_hline(yintercept = 1, linetype = "dashed") +
    scale_y_log10() +
    coord_flip() +
    theme_classic(base_size = 15) +
    labs(
      title = "Cause-specific mortality: childhood cognitive level 
versus adolescent cognitive change z-scored",
      x = "",
      y = "Hazard ratio (log scale, per 1 SD)",
      color = ""
    )
)

dev.off()


##### Figure: developmental divergence scatter for accidental mortality context

scatter_df <- model_army_all %>%
  filter(!is.na(child_g_z), !is.na(army_g_z), !is.na(army_g_resid))

agg_tiff(
  file.path(outdir, "Figure_5_developmental_divergence_scatter_600_dpi.tif"),
  width = 6.5,
  height = 6,
  units = "in",
  res = 600,
  compression = "lzw"
)

print(
  ggplot(scatter_df, aes(x = child_g_z, y = army_g_z)) +
    geom_point(alpha = 0.18, size = 0.8) +
    geom_abline(intercept = 0, slope = 1, linetype = "dashed") +
    theme_classic(base_size = 15) +
    labs(
      title = "Developmental divergence from childhood to adolescence",
      x = "Childhood cognitive level (z)",
      y = "Adolescent cognitive level (z)"
    )
)

dev.off()


# some simple tables for manuscript / SI

# all-cause main model table
tab_allcause_main <- extract_joint_cox(
  m_4853_child_armyresid_pedu,
  cause_label = "All-cause",
  n_deaths = sum(model_army_all$ev_allcause, na.rm = TRUE)
) %>%
  mutate(
    Predictor = recode(term,
                       child_g_z = "Childhood cognitive level",
                       army_g_resid = "Adolescent cognitive change",
                       z_parentedu_mean = "Parental education"),
    HR_CI = paste0(sprintf("%.2f", HR), " (",
                   sprintf("%.2f", lower), "\u2013",
                   sprintf("%.2f", upper), ")"),
    p_fmt = fmt_p(p)
  ) %>%
  select(Predictor, HR_CI, p_fmt)

tab_allcause_main

# cause-specific compact table for child and change only
tab_causes_main <- tab_causes_joint %>%
  filter(term %in% c("child_g_z", "army_g_resid")) %>%
  mutate(
    Predictor = recode(term,
                       child_g_z = "Childhood cognitive level",
                       army_g_resid = "Adolescent cognitive change"),
    HR_CI = paste0(sprintf("%.2f", HR), " (",
                   sprintf("%.2f", lower), "\u2013",
                   sprintf("%.2f", upper), ")"),
    p_fmt = fmt_p(p)
  ) %>%
  select(cause, deaths, Predictor, HR_CI, p_fmt)

tab_causes_main


# save tables as tab-separated files if need-be

write.table(
  tab_allcause_main,
  file = file.path(outdir, "Table_main_allcause.tsv"),
  sep = "\t",
  row.names = FALSE,
  quote = FALSE
)

write.table(
  tab_causes_main,
  file = file.path(outdir, "Table_main_cause_specific.tsv"),
  sep = "\t",
  row.names = FALSE,
  quote = FALSE
)

write.table(
  tab_causes_joint_clean,
  file = file.path(outdir, "Table_SI_cause_specific_full.tsv"),
  sep = "\t",
  row.names = FALSE,
  quote = FALSE
)

#summaries for interpretation

# event counts by cause
with(model_army_all, c(
  allcause = sum(ev_allcause, na.rm = TRUE),
  cancer = sum(ev_cancer, na.rm = TRUE),
  cvd = sum(ev_cvd, na.rm = TRUE),
  resp = sum(ev_resp, na.rm = TRUE),
  external = sum(ev_external, na.rm = TRUE),
  accidental = sum(ev2_accidental, na.rm = TRUE),
  suicide = sum(ev2_suicide, na.rm = TRUE),
  homicide = sum(ev2_homicide, na.rm = TRUE),
  undetermined = sum(ev2_undetermined, na.rm = TRUE),
  other = sum(ev_other, na.rm = TRUE)
))


# done

#do panelmto show individual variation

#show all, I think is much better!
#but others can decide

agg_tiff(
  file.path(outdir, "Fig_5_Panel_A_scatter_600_dpi.tif"),
  width = 7,
  height =5,
  units = "in",
  res = 600,
  compression ="lzw"
)

print(
  ggplot(model_army_all,
         aes(x =child_g_z, y = army_g_z)) +
    geom_point(color = "grey40", alpha = 0.08, size = 0.8)+
    geom_abline(intercept = 0, slope =1,
                color = "black", linewidth = 0.7)+
    coord_equal(xlim = c(-3,3), ylim = c(-3,3))+
    labs(
      x = "Childhood cognitive level (age 13)",
      y = "Adolescent cognitive level (age 18)"
    )+
    theme_classic(base_size = 13)
)

dev.off()

###########exploratory anaylyses of correlates of cognitive change#########
#cogn change correlates .15 with cognitive change
cor.test (model_army_all$army_g_resid, model_army_all$z_parentedu_mean, use = "pairwise.complete.obs")

#######Look at 1948 data on distance to school etc in rel to change###
#ugu1948:
#RFGSOC - father occupation grouped (6 classes, numeric)
#RS6ROTC - route btw home and compulsory school, 1-5 (more than 80 min)
#RSROTJ - route btw home and junior secondary schoool, same scale

cor.test(model_army_data1948$army_g_resid, model_army_data1948$RS6ROTU, use = "pairwise.complete.obs")
#ROTJ (and ROTU) correlates -.13 with cognitive change
cor.test (model_army_data1948$army_g_resid, model_army_data1948$RS6ROTJ, use = "pairwise.complete.obs")
cor.test(model_army_data1948$army_g_resid, model_army_data1948$RS6ROTC, use = "pairwise.complete.obs")
cor.test(model_army_data1948$army_g_resid, model_army_data1948$RFGSOC, use = "pairwise.complete.obs")

model_army_all_1948 <- model_army_all %>%
  filter (cohort == 1948)

model_army_data1948 <- model_army_all_1948%>% 
  left_join(model_army_data1948_select, by = "ID")

m_48_accidental <-coxph(
  Surv(start_age, stop_age, ev2_accidental) ~ 
    child_g_z + army_g_resid, 
  data = model_army_data1948,
  weights = NULL)

summary (m_48_accidental)


#recode paternal occupation 0 to na
#my signs: §|~ %>% $ {} [ ]
model_army_data1948 <- model_army_data1948%>%
  mutate (paternal_occ_cat = case_when(
    RFGSOC ==0 ~ NA_real_,
    TRUE ~ RFGSOC))

#and recode to cat factor with labels
model_army_data1948 <- model_army_data1948%>%
  mutate (paternal_occ_cat = factor(paternal_occ_cat,
                                    levels = c(10,11,12,13,14),
                                    labels = c(
                                      "A: academic/professional",
                                      "B: higher offcial/business",
                                      "C: other officials/business",
                                      "D: farmers",
                                      "E: workers")))

###########Now look at armydata for 1953######

army1953_select <-read.csv ("/safe/data/KBW/select_army1953.csv")

model_army_all_1953 <- model_army_all %>%
  filter (cohort == 1953)

model_army_data1953 <- model_army_all_1953%>%
  left_join(army1953_select, by = "ID")



#######army correlates#######

#recode 9s which is missing to NA in mother father edu in 1948
ugu1953_select_uguarmy <- ugu1953 %>%
  mutate(
    PPRF_F = na_if(PPRF_F, 0))%>%
  mutate(
    PPRF_A = na_if(PPRF_A, 0))%>%
  select(ID, PPRF_F, PPRF, PPRF_A, PPRF_B, PPRF_F )

model_army_data1953 <- model_army_data1953%>% 
  left_join(ugu1953_select_uguarmy, by = "ID")

#how much they change 13-18 correlates.21 with their education level
cor(model_army_data1953$army_g_resid, model_army_data1953$army_edu_sko12, use = "pairwise.complete.obs")
#it correlates only -.09 with whether they categorically have a disease or not at age 18
cor(model_army_data1953$army_g_resid, model_army_data1953$Dis01, use = "pairwise.complete.obs")
cor(model_army_data1953$army_g_resid, model_army_data1953$psych_290_315, use = "pairwise.complete.obs")


# see if including their education level at 18 attenuates the relationship
#with accidental death
#first see if it exists in the 1953 cohort alone,
#it does for both child and change (HRs: .79 and .78; CIs .74-.84; .70-.87)
m_53_main <-coxph(
  Surv(start_age, stop_age, death) ~ 
    child_g_z + army_g_resid, 
  data = model_army_data1953,
  weights = NULL)

summary (m_53_main)

#it does, with n = 4411, 113 acc. deaths, HR cog resid: .73, CI: .56-.97
m_53_accidental <-coxph(
  Surv(start_age, stop_age, ev2_accidental) ~ 
    child_g_z + army_g_resid, 
  data = model_army_data1953,
  weights = NULL)

summary (m_53_accidental)

##check distribution of student rurality ; most live very close to upper edu (val of 1 most common)
ggplot(ugu1948, aes(x = RS6ROTU)) +
  geom_histogram(bins = 30, alpha = 0.7) +
  geom_density() +
  labs(
    title = "Distribution of RS6ROTU",
    x = "student distance to upper edu",
    y = "Count"
  ) +
  theme_minimal()

######descriptives table########

table (model_army_all$parentedu_mean)
summary (model_army_all$parentedu_mean)
sd (model_army_all$parentedu_mean)

table (model_army_data1948$RS6ROTJ)
table (model_army_data1948$RS6ROTU)
table (model_army_data1948$RFGSOC)
table (model_army_data1948$paternal_occ_cat)


table (model_army_data1953$army_edu_sko12)
tab <-table(model_army_data1953$army_edu_sko12)
prop.table(tab) *100

table (model_army_data1953$Dis01)
table (model_army_data1953$psych_290_315)
table (model_army_data1953$any_psych_290_315)
table (model_army_data1953$any_substance_abuse)
table (model_army_data1953$any_psychosis_295_298)
table (model_army_data1953$SYN)
table (model_army_data1953$PPRF_F)
summary (model_army_data1953$SYN)
sd(model_army_data1953$SYN, na.rm = TRUE)

#For the 1953 cohort, I need to make the disease vars mutually exclusive 
#to enter them at the same time
model_army_data1953 <- model_army_data1953 %>%
  mutate(
    psych_no_substance = if_else(any_psych_290_315 == 1 & any_substance_abuse == 0, 1,0),
    dis_no_psych =if_else(Dis01 ==1 & any_psych_290_315 == 0, 1,0)
  )
table (model_army_data1953$any_psych_290_315)
table (model_army_data1953$psych_no_substance)
table (model_army_data1953$dis_no_psych)
table (ugu1953$PPRF_F)
summary (model_army_data1953$SYN)


#test if predicts cog change, these are the models in the paper

lm_change_1948 <- model_army_data1948 %>%
  lm(army_g_resid ~ child_g_z + paternal_occ_cat + z_parentedu_mean + RS6ROTJ, data = .)

summary (lm_change_1948)

#lm_change_1953 <- model_army_data1953 %>%

lm_change_1953 <- model_army_data1953 %>%
  lm(army_g_resid ~ child_g_z + z_parentedu_mean + army_edu_sko12+
       #PPRF_F +
       dis_no_psych + psych_no_substance +
       any_substance_abuse + SYN, data = .)

summary (lm_change_1953)

#check jointly in cox for 1948
#it does, n = 5001, 1416 deaths
#comparison
m_48_main <-coxph(
  Surv(start_age, stop_age, death) ~ 
    child_g_z + army_g_resid, 
  data = model_army_data1948)

summary (m_48_main)

#does not really attenuate
m_48_main_all_adjusted <-coxph(
  Surv(start_age, stop_age, death) ~ 
    child_g_z + army_g_resid + 
    z_parentedu_mean + RS6ROTJ + paternal_occ_cat,
  data = model_army_data1948)

summary (m_48_main_all_adjusted)



#comparison
m_48_accidental_unadjusted <-coxph(
  Surv(start_age, stop_age, ev2_accidental) ~ 
    child_g_z + army_g_resid, 
  data = model_army_data1948)

summary (m_48_accidental_unadjusted)


#does not really attenuate
m_48_accidental_all_adjusted <-coxph(
  Surv(start_age, stop_age, ev2_accidental) ~ 
    child_g_z + army_g_resid + 
    z_parentedu_mean + RS6ROTJ + paternal_occ_cat,
  data = model_army_data1948)

summary (m_48_accidental_all_adjusted)

#####all cause adjustment
#comparison 
m_53_death_all_unadjusted <-coxph(
  Surv(start_age, stop_age, death) ~ 
    child_g_z + army_g_resid, 
  data = model_army_data1953)

summary (m_53_death_all_unadjusted)

#attenuates only slightly 
m_53_death_all_adjusted <-coxph(
  Surv(start_age, stop_age, death) ~ 
    child_g_z + army_g_resid + 
    z_parentedu_mean + army_edu_sko12 + dis_no_psych 
  + psych_no_substance +
    #PPRF_F +
    any_substance_abuse + SYN,
  data = model_army_data1953)

summary (m_53_death_all_adjusted)
#comparison 
m_53_accidental_all_unadjusted <-coxph(
  Surv(start_age, stop_age, ev2_accidental) ~ 
    child_g_z + army_g_resid, 
  data = model_army_data1953)

summary (m_53_accidental_all_unadjusted)

#attenuates only slightly 
m_53_accidental_all_adjusted <-coxph(
  Surv(start_age, stop_age, ev2_accidental) ~ 
    child_g_z + army_g_resid + 
    z_parentedu_mean + army_edu_sko12 + dis_no_psych 
  + psych_no_substance +
    #PPRF_F +
    any_substance_abuse + SYN,
  data = model_army_data1953)

summary (m_53_accidental_all_adjusted)



#########migration sensitivity analyses#######

#run sensitivity analysis cencoring those who migrated
#at their last migration date
#if their last migration was emigration
#and they do not have a death date that is after that
#I run a separate script for migrations
#the script migrations.R creates vars with last migration
source("/safe/data/KBW/migrations.R")

model_army_all_mig <- model_army_all %>%
  left_join(mig_last, by="ID")%>%
  mutate(
    stop_age_sens = if_else(
      !is.na(last_type) & last_type =="Utv" & death == 0 & !is.na(last_emi),#if emigrated nver returned, and no death recorded
      pmin(stop_age, as.numeric(last_emi - birth_date)/365.25), #censor folow up at last emi, and convert emidate to age scale
      stop_age #otherwise keep the original follow-up time
    )
  )%>%
  filter(stop_age>= start_age)


early_emi <- model_army_all_mig%>%
  filter (stop_age_sens< start_age)

#exclude the early emigrants with emigration date before start_age from sensitivity analysis
#those may likely be wrong, since they have data in Sweden after, but we cannot figure out
#n is then 9409
model_army_all_mig <- model_army_all %>%
  left_join(mig_last, by="ID")%>%
  mutate(
    stop_age_sens = if_else(
      !is.na(last_type) & last_type =="Utv" & death == 0 & !is.na(last_emi),#if emigrated ndver returned, and no death recorded
      pmin(stop_age, as.numeric(last_emi - birth_date)/365.25), #censor follow up at last emi, and convert emidate to age scale
      stop_age #otherwise keep the original follow-up time
    )
  )%>%
  filter(stop_age_sens>= start_age) #If filter on stop_age here rather than stop_age_sens, I get same number as in main model

#check how many actually got censored earlier
#my signs: §|~ %>% $ {} [ ]
#164 got censored earlier
sum(model_army_all_mig$stop_age_sens < model_army_all_mig$stop_age, na.rm = TRUE)

#make an ever-emigrated var
model_army_all_mig <-model_army_all_mig%>%
  mutate(ever_emigrated =if_else(!is.na(last_emi), 1,0))

model_army_all_mig <-model_army_all_mig%>%       
  mutate(emigrated_no_return = if_else(last_type =="Utv", 1,0, missing = 0))

#check if chldhood IQ or army resid predicts migration
glm_mig <-glm(ever_emigrated ~ child_g + army_g_resid,
              data =model_army_all_mig,
              family = binomial)
summary(glm_mig)
exp(coef(glm_mig))
exp(confint(glm_mig))

glm_noreturn <-glm(emigrated_no_return ~ child_g + army_g_resid,
                   data =model_army_all_mig,
                   family = binomial)
summary(glm_noreturn)
exp(coef(glm_noreturn))
exp(confint(glm_noreturn))

#Rerun first analysis with new censoring
m_4853_child_armyresid_mig <-coxph(
  Surv(start_age, stop_age_sens, death) ~ 
    child_g_z + army_g_resid +
    strata(cohort),
  data = model_army_all_mig,
  weights = NULL)
summary(m_4853_child_armyresid_mig)


#accidental death, migraton adjusted
m_4853_accidental_mig <-coxph(
  Surv(start_age, stop_age_sens, ev2_accidental) ~ 
    child_g_z + army_g_resid + 
    strata(cohort),
  data = model_army_all_mig,
  weights = NULL)
summary (m_4853_accidental_mig)

#########further analyses of extrinsic vs intrinsic ######
#map calandar range of deaths
range (format(model_army_all$death_date, "%Y"), na.rm = TRUE)

#I will make death_age for stats

model_army_all <-model_army_all%>%
  mutate (death_age = ifelse(death ==1, 
                             as.numeric(
                               difftime(death_date, birth_date, units = "days"))/365.25,
                             NA))

model_army_all%>%
  filter(ev2_accidental ==1)%>%
  count(death_age =floor(death_age))%>%
  print(n =200)

model_army_all%>%
  filter(ev_cancer ==1)%>%
  count(death_age =floor(death_age))%>%
  print(n =200)

model_army_all%>%
  filter(ev_cvd ==1)%>%
  count(death_age =floor(death_age))%>%
  print(n =200)
#make category intrisic
#my signs: §|~ %>% $ {} [ ]
model_army_all<-model_army_all%>%
  mutate(ev_intrinsic =if_else(ev_cancer ==1| ev_cvd ==1|
                                 ev_resp==1|ev_other==1, 1L, 0L))


#count
model_army_all%>%
  filter(ev_intrinsic ==1)%>%
  count(death_age =floor(death_age))%>%
  print(n =200)

model_army_all%>%
  filter(ev_external ==1)%>%
  count(death_age =floor(death_age))%>%
  print(n =200)

#model intrinsic

m_intrinsic <- coxph(
  Surv(start_age, stop_age, ev_intrinsic) ~ child_g_z + army_g_resid + z_parentedu_mean 
  + strata(cohort),
  data = model_army_all
)
summary(m_intrinsic)

m_external <- coxph(
  Surv(start_age, stop_age, ev_external) ~ child_g_z + army_g_resid + z_parentedu_mean 
  + strata(cohort),
  data = model_army_all
)
summary(m_external)

m_accidental <- coxph(
  Surv(start_age, stop_age, ev2_accidental) ~ child_g_z + army_g_resid + z_parentedu_mean 
  + strata(cohort),
  data = model_army_all
)
summary(m_accidental)



######extra analsyes####

m_4853_child_armyresid <- coxph(
  Surv(start_age, stop_age, ev_intrinsic) ~ child_g_z + army_g_resid #+ z_parentedu_mean 
  + strata(cohort),
  data = model_army_all
)
summary(m_4853_child_armyresid)

zph <-cox.zph(m_4853_child_armyresid)
print(zph)
plot(zph)

m_4853_child_armyresid_pedu <- coxph(
  Surv(start_age, stop_age, ev_allcause) ~ child_g_z + army_g_resid + strata(cohort) + z_parentedu_mean,
  data = model_army_all
)
summary(m_4853_child_armyresid_pedu)

zph <-cox.zph(m_4853_child_armyresid_pedu)
print(zph)
plot(zph)


########Cancer / accidental mortality formal heterogeneity test######
##
## Uses existing variables in model_army_all:
## start_age
## stop_age
## cohort
## child_g_z
## army_g_resid
## z_parentedu_mean
## ev_cancer
## ev2_accidental

library(survival)

dat <- model_army_all
dat$.id_stack <- seq_len(nrow(dat))


#####Function for stacked heterogeneity tests #######

make_stack <- function(dat, event_a, event_b, name_a, name_b) {
  
  d_a <- dat
  d_a$cause_group <- name_a
  d_a$event_stack <- d_a[[event_a]]
  
  d_b <- dat
  d_b$cause_group <- name_b
  d_b$event_stack <- d_b[[event_b]]
  
  out <- rbind(d_a, d_b)
  out$cause_group <- factor(out$cause_group, levels = c(name_a, name_b))
  
  out
}

test_interactions <- function(model) {
  
  cn <- names(coef(model))
  
  child_int <- cn[grepl("child_g_z:cause_group|cause_group.*:child_g_z", cn)]
  resid_int <- cn[grepl("army_g_resid:cause_group|cause_group.*:army_g_resid", cn)]
  
  run_test <- function(terms) {
    b <- coef(model)[terms]
    V <- vcov(model)[terms, terms, drop = FALSE]
    chi <- as.numeric(t(b) %*% solve(V) %*% b)
    df <- length(terms)
    p <- pchisq(chi, df = df, lower.tail = FALSE)
    
    data.frame(
      Chi_square = chi,
      df = df,
      p = p
    )
  }
  
  cat("\nChildhood cognitive level difference across causes:\n")
  print(run_test(child_int))
  
  cat("\nAdolescent cognitive change difference across causes:\n")
  print(run_test(resid_int))
  
  cat("\nJoint test of both cognitive differences across causes:\n")
  print(run_test(c(child_int, resid_int)))
}


##### Cancer vs accidental heterogeneity test #######


stack_cancer_acc <- make_stack(
  dat = dat,
  event_a = "ev_cancer",
  event_b = "ev2_accidental",
  name_a = "Cancer",
  name_b = "Accidental"
)

m_cancer_acc_het <- coxph(
  Surv(start_age, stop_age, event_stack) ~
    child_g_z * cause_group +
    army_g_resid * cause_group +
    z_parentedu_mean +
    strata(cohort, cause_group) +
    cluster(.id_stack),
  data = stack_cancer_acc
)

cat("\n\n### HETEROGENEITY: CANCER VS ACCIDENTAL ###\n")
print(summary(m_cancer_acc_het))
test_interactions(m_cancer_acc_het)

### Measurement-error calibrated HR figure #####

# a little repeat here, but wanted to put it in the same script

# event variables (already made)
model_army_all <- model_army_all %>%
  mutate(
    ev_allcause = death,
    ev_intrinsic = as.integer(death == 1 & cause_group3 == "Intrinsic"),
    ev_cancer = as.integer(death == 1 & cause_group == "Cancer"),
    ev_cvd = as.integer(death == 1 & cause_group == "Cardiovascular"),
    ev_resp = as.integer(death == 1 & cause_group == "Respiratory"),
    ev_other = as.integer(death == 1 & cause_group == "Other"),
    ev_external = as.integer(death == 1 & cause_group == "External"),
    ev2_accidental = as.integer(death == 1 & cause_group2 == "Accidental"),
    ev2_suicide = as.integer(death == 1 & cause_group2 == "Suicide")
  )
# Matrix correction from Breit-anchored model
K <- matrix(
  c(1.085, 0,
    -0.626, 1.882),
  nrow = 2,
  byrow = TRUE
)

fit_and_correct <- function(data, event_var, outcome_name) {
  
  f <- as.formula(
    paste0(
      "Surv(start_age, stop_age, ", event_var, ") ~ ",
      "child_g_z + army_g_resid + z_parentedu_mean + strata(cohort)"
    )
  )
  
  fit <- coxph(f, data = data)
  
  b <- coef(fit)[c("child_g_z", "army_g_resid")]
  V <- vcov(fit)[c("child_g_z", "army_g_resid"),
                 c("child_g_z", "army_g_resid")]
  
  se <- sqrt(diag(V))
  
  raw <- tibble(
    outcome = outcome_name,
    estimate_type = "Observed-score",
    predictor = c("Childhood cognitive level",
                  "Adolescent cognitive change"),
    beta = as.numeric(b),
    se = as.numeric(se),
    HR = exp(as.numeric(b)),
    CI_low = exp(as.numeric(b) - 1.96 * as.numeric(se)),
    CI_high = exp(as.numeric(b) + 1.96 * as.numeric(se)),
    events = sum(data[[event_var]], na.rm = TRUE)
  )
  
  b_corr <- as.vector(K %*% b)
  V_corr <- K %*% V %*% t(K)
  se_corr <- sqrt(diag(V_corr))
  
  corrected <- tibble(
    outcome = outcome_name,
    estimate_type = "Matrix-corrected",
    predictor = c("Childhood cognitive level",
                  "Adolescent cognitive change"),
    beta = b_corr,
    se = se_corr,
    HR = exp(b_corr),
    CI_low = exp(b_corr - 1.96 * se_corr),
    CI_high = exp(b_corr + 1.96 * se_corr),
    events = sum(data[[event_var]], na.rm = TRUE)
  )
  
  bind_rows(raw, corrected)
}

me_results <- bind_rows(
  fit_and_correct(model_army_all, "ev_allcause", "All-cause"),
  fit_and_correct(model_army_all, "ev_intrinsic", "Intrinsic"),
  fit_and_correct(model_army_all, "ev_cancer", "Cancer"),
  fit_and_correct(model_army_all, "ev_cvd", "Cardiovascular"),
  fit_and_correct(model_army_all, "ev_resp", "Respiratory"),
  fit_and_correct(model_army_all, "ev_other", "Other"),
  fit_and_correct(model_army_all, "ev_external", "External"),
  fit_and_correct(model_army_all, "ev2_accidental", "Accidental"),
  fit_and_correct(model_army_all, "ev2_suicide", "Suicide")
)

me_table <- me_results %>%
  mutate(
    HR_CI = sprintf("%.2f (%.2f–%.2f)", HR, CI_low, CI_high)
  ) %>%
  select(outcome, events, estimate_type, predictor, HR_CI)

write.table(
  me_table,
  file = file.path(outdir, "measurement_error_calibrated_HRs.tsv"),
  sep = "\t",
  row.names = FALSE,
  quote = FALSE
)

print(me_table)

plotdat <- me_results %>%
  mutate(
    outcome_lab = paste0(outcome, " (n = ", events, ")"),
    outcome_lab = factor(
      outcome_lab,
      levels = rev(c(
        paste0("All-cause (n = ", sum(model_army_all$ev_allcause, na.rm = TRUE), ")"),
        paste0("Intrinsic (n = ", sum(model_army_all$ev_intrinsic, na.rm = TRUE), ")"),
        paste0("Cancer (n = ", sum(model_army_all$ev_cancer, na.rm = TRUE), ")"),
        paste0("Cardiovascular (n = ", sum(model_army_all$ev_cvd, na.rm = TRUE), ")"),
        paste0("Respiratory (n = ", sum(model_army_all$ev_resp, na.rm = TRUE), ")"),
        paste0("Other (n = ", sum(model_army_all$ev_other, na.rm = TRUE), ")"),
        paste0("External (n = ", sum(model_army_all$ev_external, na.rm = TRUE), ")"),
        paste0("Accidental (n = ", sum(model_army_all$ev2_accidental, na.rm = TRUE), ")"),
        paste0("Suicide (n = ", sum(model_army_all$ev2_suicide, na.rm = TRUE), ")")
      ))
    ),
    estimate_type = factor(
      estimate_type,
      levels = c("Observed-score", "Matrix-corrected")
    ),
    predictor = factor(
      predictor,
      levels = c("Childhood cognitive level",
                 "Adolescent cognitive change")
    )
  )

p_me <- ggplot(
  plotdat,
  aes(
    x = HR,
    y = outcome_lab,
    xmin = CI_low,
    xmax = CI_high,
    color = predictor
  )
) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "grey25") +
  geom_pointrange(
    position = position_dodge(width = 0.45),
    linewidth = 0.65,
    size = 0.55
  ) +
  facet_wrap(~ estimate_type, nrow = 1) +
  scale_x_log10(
    breaks = c(0.4, 0.5, 0.7, 1.0, 1.4, 1.8),
    labels = c("0.4", "0.5", "0.7", "1.0", "1.4", "1.8")
  ) +
  coord_cartesian(xlim = c(0.35, 1.8)
  ) +
  scale_color_manual(
    values = c(
      "Childhood cognitive level" = "#00BFC4",
      "Adolescent cognitive change" = "#F8766D"
    )
  ) +
  labs(
    #title = " Cause-specific mortality associations",
    #subtitle = "Observed-score and measurement-error calibrated estimates",
    x = "Hazard ratio (log scale)",
    y = NULL,
    color = NULL
  ) +
  theme_classic(base_size = 13) +
  theme(
    legend.position = "bottom",
    plot.margin = margin(5.5, 5.5, 45, 5.5),
    strip.background = element_blank(),
    strip.text = element_text(size = 12),
    axis.text.y = element_text(size = 11),
    axis.title.x = element_text(size = 12),
    plot.title = element_text(size = 16, hjust = 0),
    plot.subtitle = element_text(size = 12),
    panel.spacing = unit(2.2, "lines")
  )

print(p_me)

ggsave(
  filename = file.path(outdir, "measurement_error_calibrated_HRs.png"),
  plot = p_me,
  width = 11,
  height = 6.5,
  dpi = 300
)


############################################################
## Intrinsic / external / accidental mortality + formal heterogeneity tests
##
## Uses existing variables in model_army_all:
## start_age
## stop_age
## cohort
## child_g_z
## army_g_resid
## z_parentedu_mean
## ev_intrinsic
## ev_cancer
## ev_external
## ev2_accidental
############################################################

library(survival)

dat <- model_army_all
dat$.id_stack <- seq_len(nrow(dat))

############################################################
## 1. Standard cause-specific Cox models
############################################################


m_accidental <- coxph(
  Surv(start_age, stop_age, ev2_accidental) ~
    child_g_z + army_g_resid + z_parentedu_mean + strata(cohort),
  data = dat
)


cat("\n\n### ACCIDENTAL ###\n")
print(summary(m_accidental))


## Function for stacked heterogeneity tests

make_stack <- function(dat, event_a, event_b, name_a, name_b) {
  
  d_a <- dat
  d_a$cause_group <- name_a
  d_a$event_stack <- d_a[[event_a]]
  
  d_b <- dat
  d_b$cause_group <- name_b
  d_b$event_stack <- d_b[[event_b]]
  
  out <- rbind(d_a, d_b)
  out$cause_group <- factor(out$cause_group, levels = c(name_a, name_b))
  
  out
}

test_interactions <- function(model) {
  
  cn <- names(coef(model))
  
  child_int <- cn[grepl("child_g_z:cause_group|cause_group.*:child_g_z", cn)]
  resid_int <- cn[grepl("army_g_resid:cause_group|cause_group.*:army_g_resid", cn)]
  
  run_test <- function(terms) {
    b <- coef(model)[terms]
    V <- vcov(model)[terms, terms, drop = FALSE]
    chi <- as.numeric(t(b) %*% solve(V) %*% b)
    df <- length(terms)
    p <- pchisq(chi, df = df, lower.tail = FALSE)
    
    data.frame(
      Chi_square = chi,
      df = df,
      p = p
    )
  }
  
  cat("\nChildhood cognitive level difference across causes:\n")
  print(run_test(child_int))
  
  cat("\nAdolescent cognitive change difference across causes:\n")
  print(run_test(resid_int))
  
  cat("\nJoint test of both cognitive differences across causes:\n")
  print(run_test(c(child_int, resid_int)))
}



##Cancer vs accidental heterogeneity test


stack_cancer_acc <- make_stack(
  dat = dat,
  event_a = "ev_cancer",
  event_b = "ev2_accidental",
  name_a = "Cancer",
  name_b = "Accidental"
)

m_cancer_acc_het <- coxph(
  Surv(start_age, stop_age, event_stack) ~
    child_g_z * cause_group +
    army_g_resid * cause_group +
    z_parentedu_mean +
    strata(cohort, cause_group) +
    cluster(.id_stack),
  data = stack_cancer_acc
)

cat("\n\n### HETEROGENEITY: CANCER VS ACCIDENTAL ###\n")
print(summary(m_cancer_acc_het))
test_interactions(m_cancer_acc_het)



