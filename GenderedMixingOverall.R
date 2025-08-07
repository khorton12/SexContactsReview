#-----------------------------------------------------------------------------------------------------------------------------------------#
# Gender differences in social contact patterns: a systematic review and meta-analysis                                                    #
# Katherine C. Horton, Anne Hoey, Richard G. White                                                                                        #
#                                                                                                                                         #
# Last updated 17 April 2018                                                                                                              #
#-----------------------------------------------------------------------------------------------------------------------------------------#

## INSTALL PACKAGES ##

library(meta)
library(metafor)
library(readxl)

## PREPARE DATASETS ##

# Import dataset

data <- read_excel("H:/My Documents/Papers/Archive/3 Systematic review of social contact patterns by sex/Datasets/Final.xlsx", sheet="Final")

# Calculate participants

data$part_C <- data$part_CM + data$part_CF
data$part_A <- data$part_AM + data$part_AF
data$part_M <- data$part_CM + data$part_AM
data$part_F <- data$part_CF + data$part_AF
data$part_All <- data$part_C + data$part_A

# Calculate denominators

data$CM_C <- data$CM_CM + data$CM_CF
data$CM_A <- data$CM_AM + data$CM_AF
data$CF_C <- data$CF_CM + data$CF_CF
data$CF_A <- data$CF_AM + data$CF_AF
data$AM_C <- data$AM_CM + data$AM_CF
data$AM_A <- data$AM_AM + data$AM_AF
data$AF_C <- data$AF_CM + data$AF_CF
data$AF_A <- data$AF_AM + data$AF_AF
data$CM_All <- data$CM_C + data$CM_A
data$CF_All <- data$CF_C + data$CF_A
data$C_All <- data$CM_All + data$CF_All
data$AM_All <- data$AM_C + data$AM_A
data$AF_All <- data$AF_C + data$AF_A
data$A_All <- data$AM_All + data$AF_All
data$M_All <- data$CM_All + data$AM_All
data$F_All <- data$CF_All + data$AF_All

# Calculate additional numerators

data$M_M <- data$CM_CM + data$CM_AM + data$AM_CM + data$AM_AM
data$F_F <- data$CF_CF + data$CF_AF + data$AF_CF + data$AF_AF
data$All_M <- data$CM_CM + data$CM_AM + data$CF_CM + data$CF_AM + data$AM_CM + data$AM_AM + data$AF_CM + data$AF_AM
data$All_F <- data$CM_CF + data$CM_AF + data$CF_CF + data$CF_AF + data$AM_CF + data$AM_AF + data$AF_CF + data$AF_AF
data$All_C <- data$CM_CM + data$CF_CM + data$AM_CM + data$AF_CM + data$CM_CF + data$CF_CF + data$AM_CF + data$AF_CF
data$All_A <- data$CM_AM + data$CF_AM + data$AM_AM + data$AF_AM + data$CM_AF + data$CF_AF + data$AM_AF + data$AF_AF

data$All_CM <- data$CM_CM + data$CF_CM + data$AM_CM + data$AF_CM
data$All_CF <- data$CM_CF + data$CF_CF + data$AM_CF + data$AF_CF
data$All_AM <- data$CM_AM + data$CF_AM + data$AM_AM + data$AF_AM
data$All_AF <- data$CM_AF + data$CF_AF + data$AM_AF + data$AF_AF

data$per_AM <- data$per_AM_AM + data$per_AM_AF + data$per_AM_CM + data$per_AM_CF
data$per_AF <- data$per_AF_AM + data$per_AF_AF + data$per_AF_CM + data$per_AF_CF
data$per_CM <- data$per_CM_AM + data$per_CM_AF + data$per_CM_CM + data$per_CM_CF
data$per_CF <- data$per_CF_AM + data$per_CF_AF + data$per_CF_CM + data$per_CF_CF

data$per_A_A <- (data$AM_AM + data$AM_AF + data$AF_AM + data$AF_AF)/
  (data$part_AM + data$part_AF)
data$per_C_A <- (data$CM_AM + data$CM_AF + data$CF_AM + data$CF_AF)/
  (data$part_CM + data$part_CF)

data$per_A <- data$A_All/data$part_A
data$per_C <- data$C_All/data$part_C

# Subset studies with children

childdata <- subset(data, part_C != 0)

# Subset studies with adults

adultdata <- subset(data, part_A != 0)


## GENERAL INFORMATION ##

# Number of studies and countries

length(unique(data$study_id))
length(unique(data$Country))

table(data$Region)
table(data$National)
table(data$IncomeLevel)
table(data$TB)
table(data$Days)
table(data$AgeA)
table(data$AgeC)
table(data$GenderPartA)
table(data$GenderPartC)

# Number of participants and matched contacts with age/gender data

sum(data$part_All)

data$MF_All <- data$M_All + data$F_All
sum(data$MF_All)

# Number of participants and matched contacts with age/gender data by age/sex

sum(data$part_M)
sum(data$part_F)
sum(data$part_C)
sum(data$part_A)

sum(data$part_CM)
sum(data$part_CF)
sum(data$part_AM)
sum(data$part_AF)

sum(data$All_M)
sum(data$All_F)
sum(data$All_C)
sum(data$All_A)

sum(data$All_CM)
sum(data$All_CF)
sum(data$All_AM)
sum(data$All_AF)

# Number of participants 

aggregate(data$part_All, by=list(Category=data$Region), FUN=sum)
aggregate(data$part_All, by=list(Category=data$National), FUN=sum)
aggregate(data$part_All, by=list(Category=data$IncomeLevel), FUN=sum)
aggregate(data$part_All, by=list(Category=data$TB), FUN=sum)
aggregate(data$part_All, by=list(Category=data$Days), FUN=sum)
aggregate(data$part_All, by=list(Category=data$AgeA), FUN=sum)
aggregate(data$part_All, by=list(Category=data$AgeC), FUN=sum)
aggregate(data$part_All, by=list(Category=data$GenderPartA), FUN=sum)
aggregate(data$part_All, by=list(Category=data$GenderPartC), FUN=sum)

   # ## PARTICIPATION ##
   # 
   # # Proportion of male participation
   # 
   # particip_m <- metaprop(part_M, part_All, study_id, data=data, comb.random=TRUE)
   # print(particip_m, digits=2)
   # 
   # # Proportion of male participation among children
   # 
   # particip_cm <- metaprop(part_CM, part_C, study_id, data=childdata, comb.random=TRUE)
   # print(particip_cm, digits=2)
   # 
   # # Proportion of male participation among adults
   # 
   # particip_am <- metaprop(part_AM, part_A, study_id, data=adultdata, comb.random=TRUE)
   # print(particip_am, digits=2)

## GENDERED CONTACT PATTERNS ##

# Average number of contacts

data$AM_AvgNum <- data$AM_All/data$part_AM
summary(data$AM_AvgNum)

data$AF_AvgNum <- data$AF_All/data$part_AF
summary(data$AF_AvgNum)

# Proportion of within-gender mixing among boys/men

mix_m <- metaprop(M_M, M_All, study_id, data=data, comb.random=TRUE)
print(mix_m, digits=2)

# Proportion of within-gender mixing among girls/women

mix_f <- metaprop(F_F, F_All, study_id, data=data, comb.random=TRUE)
print(mix_f, digits=2)

## GENDERED CONTACT PATTERNS AMONG CHILDREN ##

# Average number of contacts among boys and girls

data$C_AvgNum <- data$C_All/data$part_C
summary(data$C_AvgNum)

data$CM_AvgNum <- data$CM_All/data$part_CM
summary(data$CM_AvgNum)

data$CF_AvgNum <- data$CF_All/data$part_CF
summary(data$CF_AvgNum)

# Proportion of within-gender mixing among boys

mix_cm <- metaprop(CM_CM, CM_C, study_id, data=childdata, comb.random=TRUE)
print(mix_cm, digits=2)

# Proportion of within-gender mixing among girls

mix_cf <- metaprop(CF_CF, CF_C, study_id, data=childdata, comb.random=TRUE)
print(mix_cf, digits=2)

# Proportion of within-gender mixing among boys with adults

mix_cma <- metaprop(CM_AM, CM_A, study_id, data=childdata, comb.random=TRUE)
print(mix_cma, digits=2)

# Proportion of within-gender mixing among girls with adults

mix_cfa <- metaprop(CF_AF, CF_A, study_id, data=childdata, comb.random=TRUE)
print(mix_cfa, digits=2)

## GENDERED CONTACT PATTERNS AMONG ADULTS ##

# Average number of contacts among men and women

data$A_AvgNum <- data$A_All/data$part_A
summary(data$A_AvgNum)

data$AM_AvgNum <- data$AM_All/data$part_AM
summary(data$AM_AvgNum)

data$AF_AvgNum <- data$AF_All/data$part_AF
summary(data$AF_AvgNum)

# Proportion of within-gender mixing among men

mix_am <- metaprop(AM_AM, AM_A, study_id, data=adultdata, comb.random=TRUE)
print(mix_am, digits=2)

# Proportion of within-gender mixing among women

mix_af <- metaprop(AF_AF, AF_A, study_id, data=adultdata, comb.random=TRUE)
print(mix_af, digits=2)

  # Added 05 Oct 2020
  # Proportion of within-sex mixing among adults (combining men and women)

  adultdata$A_Asame <- adultdata$AM_AM + adultdata$AF_AF
  adultdata$A_Aall  <- adultdata$AM_A  + adultdata$AF_A
  
  mix_a <- metaprop(A_Asame, A_Aall, study_id, data=adultdata, comb.random=TRUE)
  print(mix_a, digits=2)

# Proportion of within-gender mixing among men with children

mix_amc <- metaprop(AM_CM, AM_C, study_id, data=adultdata, comb.random=TRUE)
print(mix_amc, digits=2)

# Proportion of within-gender mixing among women with children

mix_afc <- metaprop(AF_CF, AF_C, study_id, data=adultdata, comb.random=TRUE)
print(mix_afc, digits=2)

# ## SUB-GROUP ANALYSES: PROPORTION OF WITHIN-GENDER MIXING ##
   # 
   # # Proportion of within-gender mixing among boys/men by region
   # 
   # mix_m_region <- metaprop(M_M, M_All, study_id, data=data, byvar=Region, comb.random=TRUE)
   # print(mix_m_region, digits=2)
   # 
   # # Proportion of within-gender mixing among girls/women by region
   # 
   # mix_f_region <- metaprop(F_F, F_All, study_id, data=data, byvar=Region, comb.random=TRUE)
   # print(mix_f_region, digits=2)
   # 
   # # Proportion of within-gender mixing among boys/men by income level
   # 
   # mix_m_income <- metaprop(M_M, M_All, study_id, data=data, byvar=IncomeLevel, comb.random=TRUE)
   # print(mix_m_income, digits=2)
   # 
   # # Proportion of within-gender mixing among girls/women by income level
   # 
   # mix_f_income <- metaprop(F_F, F_All, study_id, data=data, byvar=IncomeLevel, comb.random=TRUE)
   # print(mix_f_income, digits=2)
   # 
   # # Proportion of within-gender mixing among boys/men by TB burden
   # 
   # mix_m_tb <- metaprop(M_M, M_All, study_id, data=data, byvar=TB, comb.random=TRUE)
   # print(mix_m_tb, digits=2)
   # 
   # # Proportion of within-gender mixing among girls/women by TB burden
   # 
   # mix_f_tb <- metaprop(F_F, F_All, study_id, data=data, byvar=TB, comb.random=TRUE)
   # print(mix_f_tb, digits=2)
   # 
   # # Proportion of within-gender mixing among boys/men by sampling
   # 
   # mix_m_sampling <- metaprop(M_M, M_All, study_id, data=data, byvar=Sampling, comb.random=TRUE)
   # print(mix_m_sampling, digits=2)
   # 
   # # Proportion of within-gender mixing among girls/women by sampling
   # 
   # mix_f_sampling <- metaprop(F_F, F_All, study_id, data=data, byvar=Sampling, comb.random=TRUE)
   # print(mix_f_sampling, digits=2)
   # 
   # # Proportion of within-gender mixing among boys/men by collection
   # 
   # mix_m_collection <- metaprop(M_M, M_All, study_id, data=data, byvar=Collection, comb.random=TRUE)
   # print(mix_m_collection, digits=2)
   # 
   # # Proportion of within-gender mixing among girls/women by collection
   # 
   # mix_f_collection <- metaprop(F_F, F_All, study_id, data=data, byvar=Collection, comb.random=TRUE)
   # print(mix_f_collection, digits=2)
   # 
   # # Proportion of within-gender mixing among boys/men by design
   # 
   # mix_m_design <- metaprop(M_M, M_All, study_id, data=data, byvar=Design, comb.random=TRUE)
   # print(mix_m_design, digits=2)
   # 
   # # Proportion of within-gender mixing among girls/women by design
   # 
   # mix_f_design <- metaprop(F_F, F_All, study_id, data=data, byvar=Design, comb.random=TRUE)
   # print(mix_f_design, digits=2)
   # 
   # # Proportion of within-gender mixing among men/boys by age cut-off
   # 
   # mix_m_age <- metaprop(M_M, M_All, study_id, data=data, byvar=AgeCutOff, comb.random=TRUE)
   # print(mix_m_age, digits=2)
   # 
   # # Proportion of within-gender mixing among women/girls by age cut-off
   # 
   # mix_f_age <- metaprop(F_F, F_All, study_id, data=data, byvar=AgeCutOff, comb.random=TRUE)
   # print(mix_f_age, digits=2)
   # 
   # # Proportion of within-gender mixing among men/boys by length of study
   # 
   # mix_m_length <- metaprop(M_M, M_All, study_id, data=data, byvar=Days, comb.random=TRUE)
   # print(mix_m_length, digits=2)
   # 
   # # Proportion of within-gender mixing among women/girls by length of study
   # 
   # mix_f_length <- metaprop(F_F, F_All, study_id, data=data, byvar=Days, comb.random=TRUE)
   # print(mix_f_length, digits=2)

sink("Subgroup_C.txt")

## SUB-GROUP ANALYSES: PROPORTION OF WITHIN-GENDER MIXING AMONG CHILDREN ##

# Proportion of within-gender mixing among boys by region

mix_cm_region <- metaprop(CM_CM, CM_C, study_id, data=childdata, byvar=Region, comb.random=TRUE)
print(mix_cm_region, digits=2)

# Proportion of within-gender mixing among girls by region

mix_cf_region <- metaprop(CF_CF, CF_C, study_id, data=childdata, byvar=Region, comb.random=TRUE)
print(mix_cf_region, digits=2)

# Proportion of within-gender mixing among boys by income level

mix_cm_income <- metaprop(CM_CM, CM_C, study_id, data=childdata, byvar=IncomeLevel, comb.random=TRUE)
print(mix_cm_income, digits=2)

# Proportion of within-gender mixing among girls by income level

mix_cf_income <- metaprop(CF_CF, CF_C, study_id, data=childdata, byvar=IncomeLevel, comb.random=TRUE)
print(mix_cf_income, digits=2)

# Proportion of within-gender mixing among boys by TB burden

mix_m_tb <- metaprop(CM_CM, CM_C, study_id, data=childdata, byvar=TB, comb.random=TRUE)
print(mix_m_tb, digits=2)

# Proportion of within-gender mixing among girls by TB burden

mix_f_tb <- metaprop(CF_CF, CF_C, study_id, data=childdata, byvar=TB, comb.random=TRUE)
print(mix_f_tb, digits=2)

# Proportion of within-gender mixing among boys by sampling

mix_m_sampling <- metaprop(CM_CM, CM_C, study_id, data=childdata, byvar=Sampling, comb.random=TRUE)
print(mix_m_sampling, digits=2)

# Proportion of within-gender mixing among girls by sampling

mix_f_sampling <- metaprop(CF_CF, CF_C, study_id, data=childdata, byvar=Sampling, comb.random=TRUE)
print(mix_f_sampling, digits=2)

# Proportion of within-gender mixing among boys by collection

mix_m_collection <- metaprop(CM_CM, CM_C, study_id, data=childdata, byvar=Collection, comb.random=TRUE)
print(mix_m_collection, digits=2)

# Proportion of within-gender mixing among girls by collection

mix_f_collection <- metaprop(CF_CF, CF_C, study_id, data=childdata, byvar=Collection, comb.random=TRUE)
print(mix_f_collection, digits=2)

# Proportion of within-gender mixing among boys by design

mix_m_design <- metaprop(CM_CM, CM_C, study_id, data=childdata, byvar=Design, comb.random=TRUE)
print(mix_m_design, digits=2)

# Proportion of within-gender mixing among girls by design

mix_f_design <- metaprop(CF_CF, CF_C, study_id, data=childdata, byvar=Design, comb.random=TRUE)
print(mix_f_design, digits=2)

# Proportion of within-gender mixing among boys by setting

mix_m_age <- metaprop(CM_CM, CM_C, study_id, data=childdata, byvar=National, comb.random=TRUE)
print(mix_m_age, digits=2)

# Proportion of within-gender mixing among girls by setting

mix_f_age <- metaprop(CF_CF, CF_C, study_id, data=childdata, byvar=National, comb.random=TRUE)
print(mix_f_age, digits=2)

# Proportion of within-gender mixing among boys by length of study

mix_m_design <- metaprop(CM_CM, CM_C, study_id, data=childdata, byvar=Days, comb.random=TRUE)
print(mix_m_design, digits=2)

# Proportion of within-gender mixing among girls by length of study

mix_f_length <- metaprop(CF_CF, CF_C, study_id, data=childdata, byvar=Days, comb.random=TRUE)
print(mix_f_length, digits=2)

# Proportion of within-gender mixing among boys by AgeCutOff

mix_m_design <- metaprop(CM_CM, CM_C, study_id, data=childdata, byvar=AgeCutOff, comb.random=TRUE)
print(mix_m_design, digits=2)

# Proportion of within-gender mixing among girls by AgeCutOff

mix_f_length <- metaprop(CF_CF, CF_C, study_id, data=childdata, byvar=AgeCutOff, comb.random=TRUE)
print(mix_f_length, digits=2)

# Proportion of within-gender mixing among boys by AgeA (participants)

mix_m_design <- metaprop(CM_CM, CM_C, study_id, data=childdata, byvar=AgeA, comb.random=TRUE)
print(mix_m_design, digits=2)

# Proportion of within-gender mixing among girls by AgeA (participants)

mix_f_length <- metaprop(CF_CF, CF_C, study_id, data=childdata, byvar=AgeA, comb.random=TRUE)
print(mix_f_length, digits=2)

# Proportion of within-gender mixing among boys by AgeC

mix_m_design <- metaprop(CM_CM, CM_C, study_id, data=childdata, byvar=AgeC, comb.random=TRUE)
print(mix_m_design, digits=2)

# Proportion of within-gender mixing among girls by AgeC

mix_f_length <- metaprop(CF_CF, CF_C, study_id, data=childdata, byvar=AgeC, comb.random=TRUE)
print(mix_f_length, digits=2)

# Proportion of within-gender mixing among boys by GenderPartC

mix_m_design <- metaprop(CM_CM, CM_C, study_id, data=childdata, byvar=GenderPartC, comb.random=TRUE)
print(mix_m_design, digits=2)

# Proportion of within-gender mixing among girls by GenderPartC

mix_f_length <- metaprop(CF_CF, CF_C, study_id, data=childdata, byvar=GenderPartC, comb.random=TRUE)
print(mix_f_length, digits=2)
sink()
sink("Subgroup_A.txt")

## SUB-GROUP ANALYSES: PROPORTION OF WITHIN-GENDER MIXING AMONG ADULTS ##

# Proportion of within-gender mixing among men by region

mix_cm_region <- metaprop(AM_AM, AM_A, study_id, data=adultdata, byvar=Region, comb.random=TRUE)
print(mix_cm_region, digits=2)

# Proportion of within-gender mixing among women by region

mix_cf_region <- metaprop(AF_AF, AF_A, study_id, data=adultdata, byvar=Region, comb.random=TRUE)
print(mix_cf_region, digits=2)

# Proportion of within-gender mixing among men by income level

mix_cm_income <- metaprop(AM_AM, AM_A, study_id, data=adultdata, byvar=IncomeLevel, comb.random=TRUE)
print(mix_cm_income, digits=2)

# Proportion of within-gender mixing among women by income level

mix_cf_income <- metaprop(AF_AF, AF_A, study_id, data=adultdata, byvar=IncomeLevel, comb.random=TRUE)
print(mix_cf_income, digits=2)

# Proportion of within-gender mixing among men by TB burden

mix_m_tb <- metaprop(AM_AM, AM_A, study_id, data=adultdata, byvar=TB, comb.random=TRUE)
print(mix_m_tb, digits=2)

# Proportion of within-gender mixing among women by TB burden

mix_f_tb <- metaprop(AF_AF, AF_A, study_id, data=adultdata, byvar=TB, comb.random=TRUE)
print(mix_f_tb, digits=2)

# Proportion of within-gender mixing among men by sampling

mix_m_sampling <- metaprop(AM_AM, AM_A, study_id, data=adultdata, byvar=Sampling, comb.random=TRUE)
print(mix_m_sampling, digits=2)

# Proportion of within-gender mixing among women by sampling

mix_f_sampling <- metaprop(AF_AF, AF_A, study_id, data=adultdata, byvar=Sampling, comb.random=TRUE)
print(mix_f_sampling, digits=2)

# Proportion of within-gender mixing among men by collection

mix_m_collection <- metaprop(AM_AM, AM_A, study_id, data=adultdata, byvar=Collection, comb.random=TRUE)
print(mix_m_collection, digits=2)

# Proportion of within-gender mixing among women by collection

mix_f_collection <- metaprop(AF_AF, AF_A, study_id, data=adultdata, byvar=Collection, comb.random=TRUE)
print(mix_f_collection, digits=2)

# Proportion of within-gender mixing among men by design

mix_m_design <- metaprop(AM_AM, AM_A, study_id, data=adultdata, byvar=Design, comb.random=TRUE)
print(mix_m_design, digits=2)

# Proportion of within-gender mixing among women by design

mix_f_design <- metaprop(AF_AF, AF_A, study_id, data=adultdata, byvar=Design, comb.random=TRUE)
print(mix_f_design, digits=2)

# Proportion of within-gender mixing among men by setting

mix_m_age <- metaprop(AM_AM, AM_A, study_id, data=adultdata, byvar=National, comb.random=TRUE)
print(mix_m_age, digits=2)

# Proportion of within-gender mixing among women by setting

mix_f_age <- metaprop(AF_AF, AF_A, study_id, data=adultdata, byvar=National, comb.random=TRUE)
print(mix_f_age, digits=2)

# Proportion of within-gender mixing among men by length of study

mix_m_design <- metaprop(AM_AM, AM_A, study_id, data=adultdata, byvar=Days, comb.random=TRUE)
print(mix_m_design, digits=2)

# Proportion of within-gender mixing among women by length of study

mix_f_length <- metaprop(AF_AF, AF_A, study_id, data=adultdata, byvar=Days, comb.random=TRUE)
print(mix_f_length, digits=2)

# Proportion of within-gender mixing among men by AgeCutOff

mix_m_design <- metaprop(AM_AM, AM_A, study_id, data=adultdata, byvar=AgeCutOff, comb.random=TRUE)
print(mix_m_design, digits=2)

# Proportion of within-gender mixing among women by AgeCutOff

mix_f_length <- metaprop(AF_AF, AF_A, study_id, data=adultdata, byvar=AgeCutOff, comb.random=TRUE)
print(mix_f_length, digits=2)

# Proportion of within-gender mixing among men by AgeA (participants)

mix_m_design <- metaprop(AM_AM, AM_A, study_id, data=adultdata, byvar=AgeA, comb.random=TRUE)
print(mix_m_design, digits=2)

# Proportion of within-gender mixing among women by AgeA (participants)

mix_f_length <- metaprop(AF_AF, AF_A, study_id, data=adultdata, byvar=AgeA, comb.random=TRUE)
print(mix_f_length, digits=2)

# Proportion of within-gender mixing among men by AgeC

mix_m_design <- metaprop(AM_AM, AM_A, study_id, data=adultdata, byvar=AgeC, comb.random=TRUE)
print(mix_m_design, digits=2)

# Proportion of within-gender mixing among women by AgeC

mix_f_length <- metaprop(AF_AF, AF_A, study_id, data=adultdata, byvar=AgeC, comb.random=TRUE)
print(mix_f_length, digits=2)

# Proportion of within-gender mixing among men by GenderPartA

mix_m_design <- metaprop(AM_AM, AM_A, study_id, data=adultdata, byvar=GenderPartA, comb.random=TRUE)
print(mix_m_design, digits=2)

# Proportion of within-gender mixing among women by GenderPartA

mix_f_length <- metaprop(AF_AF, AF_A, study_id, data=adultdata, byvar=GenderPartA, comb.random=TRUE)
print(mix_f_length, digits=2)

sink()

wilcox.test(adultdata$per_AM,adultdata$per_AF)
wilcox.test(childdata$per_CM,childdata$per_CF)
wilcox.test(adultdata$per_A,childdata$per_C)
wilcox.test(adultdata$per_A_A,childdata$per_C_A)


