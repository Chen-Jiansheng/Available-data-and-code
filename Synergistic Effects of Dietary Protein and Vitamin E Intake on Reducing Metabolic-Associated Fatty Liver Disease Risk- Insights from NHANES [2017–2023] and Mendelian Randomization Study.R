```R
# Load packages required for data tidying
library("foreign")
library("dplyr")

####1. Data Import and Merging####

#####1.1 Demographic Data#####
# Manually set working directory, read data, select the demographic features folder via Session > Set Working Directory > Choose Directory…
##data <- read_xpt(file_path)  ##Read file individually
files <- list.files(pattern="*.xpt")
for(file in files){
  perpos <- which(strsplit(file, "")[[1]]==".")
  assign(gsub(" ","",substr(file, 1, perpos-1)),read.xport(file))
}

# Process demographic data, add year
demo_j$Year <- "2017-2018"
demo_p$Year <- "2017-2020"
demo_l$Year <- "2021-2023"
# Extract weight data
demo_p_1<- demo_p[,c("SEQN","SDMVSTRA","WTMECPRP","SDMVPSU","Year","RIAGENDR","RIDAGEYR","RIDRETH1","DMDEDUC2","DMDMARTZ","INDFMPIR")]
colnames(demo_p_1) <- c("SEQN","SDMVSTRA","WTMEC2YR","SDMVPSU","Year","RIAGENDR","RIDAGEYR","RIDRETH1","DMDEDUC2","DMDMARTL","INDFMPIR")
demo_l_1<- demo_l[,c("SEQN","SDMVSTRA","WTMEC2YR","SDMVPSU","Year","RIAGENDR","RIDAGEYR","RIDRETH1","DMDEDUC2","DMDMARTZ","INDFMPIR")]
colnames(demo_l_1) <- c("SEQN","SDMVSTRA","WTMEC2YR","SDMVPSU","Year","RIAGENDR","RIDAGEYR","RIDRETH1","DMDEDUC2","DMDMARTL","INDFMPIR")
wt_dat <- rbind(
  demo_j[,c("SEQN","SDMVSTRA","WTMEC2YR","SDMVPSU","Year")],
  demo_p_1[,c("SEQN","SDMVSTRA","WTMEC2YR","SDMVPSU","Year")],
  demo_l_1[,c("SEQN","SDMVSTRA","WTMEC2YR","SDMVPSU","Year")])
DEMO <- rbind(
  demo_j[,c("SEQN","RIAGENDR","RIDAGEYR","RIDRETH1","DMDEDUC2","DMDMARTL","INDFMPIR")],
  demo_p_1[,c("SEQN","RIAGENDR","RIDAGEYR","RIDRETH1","DMDEDUC2","DMDMARTL","INDFMPIR")],
  demo_l_1[,c("SEQN","RIAGENDR","RIDAGEYR","RIDRETH1","DMDEDUC2","DMDMARTL","INDFMPIR")]) 
# Rename variables
DEMO_dat1 <- rename(.data=DEMO,
                    Gender=RIAGENDR,
                    Age=RIDAGEYR,
                    Race=RIDRETH1,
                    PIR=INDFMPIR,##Poverty: two variables, one in DEMO and one in exam
                    education=DMDEDUC2, #Adults 20+
                    Marital=DMDMARTL,
                    PIR=INDFMPIR)
DEMO_dat<-full_join(DEMO_dat1,wt_dat,by="SEQN")
#####1.2 MAFLD Data#####
##CAP Data
# Manually set working directory, read data
files <- list.files(pattern="*.xpt")
for(file in files){
  perpos <- which(strsplit(file, "")[[1]]==".")
  assign(gsub(" ","",substr(file, 1, perpos-1)),read.xport(file))
}
CAP <- rbind(
  lux_j[,c("SEQN","LUXCAPM")],
  lux_p[,c("SEQN","LUXCAPM")],
  lux_l[,c("SEQN","LUXCAPM")]) 
CAP_dat <- rename(.data = CAP,
                  CAP=LUXCAPM)
##Alcohol Data
# Manually set working directory, read data
files <- list.files(pattern="*.xpt")
for(file in files){
  perpos <- which(strsplit(file, "")[[1]]==".")
  assign(gsub(" ","",substr(file, 1, perpos-1)),read.xport(file))
}

Drink1 <- rbind(
  dr1tot_j[,c("SEQN","DR1TALCO")],
  dr1tot_p[,c("SEQN","DR1TALCO")],
  dr1tot_l[,c("SEQN","DR1TALCO")]) 
Drink2 <- rbind(
  dr2tot_j[,c("SEQN","DR2TALCO")],
  dr2tot_p[,c("SEQN","DR2TALCO")],
  dr2tot_l[,c("SEQN","DR2TALCO")]) 

Drink_dat <- full_join(Drink1,Drink2,by="SEQN")

##Other Liver Disease Data
# Manually set working directory, read data
files <- list.files(pattern="*.xpt")
for(file in files){
  perpos <- which(strsplit(file, "")[[1]]==".")
  assign(gsub(" ","",substr(file, 1, perpos-1)),read.xport(file))
}


Liver_disease_HBV <- rbind(
  hepbd_j[,c("SEQN","LBDHBG")],
  hepbd_p[,c("SEQN","LBDHBG")]) 
Liver_disease_immune_viral_other <- rbind(
  mcq_j[,c("SEQN","MCQ510E","MCQ510D","MCQ510F")],
  mcq_p[,c("SEQN","MCQ510E","MCQ510D","MCQ510F")],
  mcq_l[,c("SEQN","MCQ510E","MCQ510D","MCQ510F")]) 

###2021-2023 lacks HCV questionnaire
heq_l$HEQ030 <- NA
Liver_disease_HBV_HCV <- rbind(
  heq_j[,c("SEQN","HEQ010","HEQ030")],
  heq_p[,c("SEQN","HEQ010","HEQ030")],
  heq_l[,c("SEQN","HEQ010","HEQ030")]) 

library(dplyr)
library(purrr) # Usually dplyr loads purrr automatically, but load explicitly to be safe

# Merge all data frames using reduce() and full_join()
Liver_disease <- reduce(list(Liver_disease_HBV, Liver_disease_immune_viral_other, Liver_disease_HBV_HCV),
                        full_join, by = "SEQN")
Liver_disease_dat <- rename(.data = Liver_disease,
                            HBV_HBsg = LBDHBG,
                            H_immune = MCQ510E,
                            H_viral = MCQ510D,
                            H_other = MCQ510F,
                            HBV_Q = HEQ010,
                            HCV_Q = HEQ030)

## Diabetes and Glucose Data
# Manually set working directory, read data
files <- list.files(pattern="*.xpt")
for(file in files){
  perpos <- which(strsplit(file, "")[[1]]==".")
  assign(gsub(" ","",substr(file, 1, perpos-1)),read.xport(file))
}
diabete <- rbind(
  diq_j[,c("SEQN","DIQ070")],
  diq_p[,c("SEQN","DIQ070")],
  diq_l[,c("SEQN","DIQ070")]) 
##Change path
Fasting <- rbind(
  glu_j[,c("SEQN","LBDGLUSI")],
  glu_p[,c("SEQN","LBDGLUSI")],
  glu_l[,c("SEQN","LBDGLUSI")]) 
##Change path
HBA1C <- rbind(
  ghb_j[,c("SEQN","LBXGH")],
  ghb_p[,c("SEQN","LBXGH")],
  ghb_l[,c("SEQN","LBXGH")]) 
##Change path
Fasting_insulin <- rbind(
  ins_j[,c("SEQN","LBXIN")],
  ins_p[,c("SEQN","LBXIN")],
  ins_l[,c("SEQN","LBXIN")]) 
# Merge all data frames
diabetes_disease <- reduce(list(diabete, Fasting, HBA1C, Fasting_insulin),
                           full_join, by = "SEQN")
diabetes_disease_dat <- rename(.data = diabetes_disease,
                               diabete = DIQ070,
                               Fasting = LBDGLUSI,
                               HBA1C =LBXGH,
                               Fasting_insulin = LBXIN)

## BMI and Waist Circumference Data
# Manually set working directory, read data
files <- list.files(pattern="*.xpt")
for(file in files){
  perpos <- which(strsplit(file, "")[[1]]==".")
  assign(gsub(" ","",substr(file, 1, perpos-1)),read.xport(file))
}
BMIWC <- rbind(
  bmx_j[,c("SEQN","BMXBMI","BMXWAIST")],
  bmx_p[,c("SEQN","BMXBMI","BMXWAIST")],
  bmx_l[,c("SEQN","BMXBMI","BMXWAIST")]) 
BMIWC_dat <- rename(.data = BMIWC,
                    BMI = BMXBMI,
                    WC = BMXWAIST)
## Hypertension Data
# Manually set working directory, read data
files <- list.files(pattern="*.xpt")
for(file in files){
  perpos <- which(strsplit(file, "")[[1]]==".")
  assign(gsub(" ","",substr(file, 1, perpos-1)),read.xport(file))
}
hypertension_E <- rbind(
  bpxo_j[,c("SEQN","BPXOSY1","BPXOSY2","BPXOSY3","BPXODI1","BPXODI2","BPXODI3")],
  bpxo_p[,c("SEQN","BPXOSY1","BPXOSY2","BPXOSY3","BPXODI1","BPXODI2","BPXODI3")],
  bpxo_l[,c("SEQN","BPXOSY1","BPXOSY2","BPXOSY3","BPXODI1","BPXODI2","BPXODI3")]) 
bpq_l$BPQ040A <- NA
hypertension_Q <- rbind(
  bpq_j[,c("SEQN","BPQ020","BPQ040A")],
  bpq_p[,c("SEQN","BPQ020","BPQ040A")],
  bpq_l[,c("SEQN","BPQ020","BPQ040A")])
hypertension <- full_join(hypertension_E,hypertension_Q,by = "SEQN")
hypertension_dat <- rename(.data = hypertension,
                           hypertension = BPQ020,
                           hypertension_drug = BPQ040A)
## Triglyceride Data
# Manually set working directory, read data
files <- list.files(pattern="*.xpt")
for(file in files){
  perpos <- which(strsplit(file, "")[[1]]==".")
  assign(gsub(" ","",substr(file, 1, perpos-1)),read.xport(file))
}

TRIGLY <- rbind(
  trigly_j[,c("SEQN","LBXTR")],
  trigly_p[,c("SEQN","LBXTR")]) 
TG_dat <- rename(.data = TRIGLY,
                 TG = LBXTR )
## HDL-C Data
# Manually set working directory, read data
files <- list.files(pattern="*.xpt")
for(file in files){
  perpos <- which(strsplit(file, "")[[1]]==".")
  assign(gsub(" ","",substr(file, 1, perpos-1)),read.xport(file))
}
##2021-2023: BPQ090D renamed to BPQ101D
bpq_l <- rename(.data = bpq_l,
                BPQ090D = BPQ101D)
HDLC_Q <- rbind(
  bpq_j[,c("SEQN","BPQ080","BPQ090D")],
  bpq_p[,c("SEQN","BPQ080","BPQ090D")],
  bpq_l[,c("SEQN","BPQ080","BPQ090D")]) 
HDLC_L <- rbind(
  hdl_j[,c("SEQN","LBDHDD")],
  hdl_p[,c("SEQN","LBDHDD")],
  hdl_p[,c("SEQN","LBDHDD")]) 
HDLC <- full_join(HDLC_L,HDLC_Q,by="SEQN")
HDLC_dat <- rename(.data = HDLC,
                   HDLC =  LBDHDD,
                   h_HDLC = BPQ080,
                   drug_HDLC = BPQ090D)
## CRP Data
# Manually set working directory, read data
files <- list.files(pattern="*.xpt")
for(file in files){
  perpos <- which(strsplit(file, "")[[1]]==".")
  assign(gsub(" ","",substr(file, 1, perpos-1)),read.xport(file))
}

CRP_L <- rbind(
  hscrp_j[,c("SEQN","LBXHSCRP")],
  hscrp_p[,c("SEQN","LBXHSCRP")],
  hscrp_l[,c("SEQN","LBXHSCRP")]) 

CRP_dat <- rename(.data=CRP_L,
                  CRP = LBXHSCRP)


## Physical Activity Data
# Manually set working directory, read data
files <- list.files(pattern="*.xpt")
for(file in files){
  perpos <- which(strsplit(file, "")[[1]]==".")
  assign(gsub(" ","",substr(file, 1, perpos-1)),read.xport(file))
}
PA <- rbind(
  paq_j[,c("SEQN","PAQ605","PAQ620","PAD680")],
  paq_p[,c("SEQN","PAQ605","PAQ620","PAD680")],
  paq_l[,c("SEQN","PAQ605","PAQ620","PAD680")]) 
PA_dat <- rename(.data=PA,
                 Vigorous= PAQ605,
                 Moderate= PAQ620,
                 sedentary=PAD680)
## Smoking Data
# Manually set working directory, read data
files <- list.files(pattern="*.xpt")
for(file in files){
  perpos <- which(strsplit(file, "")[[1]]==".")
  assign(gsub(" ","",substr(file, 1, perpos-1)),read.xport(file))
}
Smoke <- rbind(
  smq_j[,c("SEQN","SMQ020","SMQ040")],
  smq_p[,c("SEQN","SMQ020","SMQ040")],
  smq_l[,c("SEQN","SMQ020","SMQ040")]) 
smoke_dat <- rename(.data=Smoke,
                    Nowsmoke= SMQ020,
                    Eversmoke= SMQ040)
## Comorbidity Data
# Manually set working directory, read data
files <- list.files(pattern="*.xpt")
for(file in files){
  perpos <- which(strsplit(file, "")[[1]]==".")
  assign(gsub(" ","",substr(file, 1, perpos-1)),read.xport(file))
}

co_disease_kindey <- rbind(
  kiq_u_j[,c("SEQN","KIQ022")],
  kiq_u_p[,c("SEQN","KIQ022")],
  kiq_u_l[,c("SEQN","KIQ022")]) 
co_disease_2 <- rbind(
  mcq_j[,c("SEQN","MCQ160B","MCQ160C","MCQ160D","MCQ160E","MCQ160F","MCQ220")],
  mcq_p[,c("SEQN","MCQ160B","MCQ160C","MCQ160D","MCQ160E","MCQ160F","MCQ220")],
  mcq_l[,c("SEQN","MCQ160B","MCQ160C","MCQ160D","MCQ160E","MCQ160F","MCQ220")]) 
co_disease <- full_join(co_disease_kindey,co_disease_2,by="SEQN")
co_disease_dat <- rename(.data=co_disease,
                         kidneyfailure= KIQ022,
                         heartfailure = MCQ160B,
                         heartdisease= MCQ160C,
                         angnia = MCQ160D,
                         heartattack= MCQ160E,
                         stroke= MCQ160F,
                         cancer= MCQ220)

## Protein Data
# Manually set working directory, read data
files <- list.files(pattern="*.xpt")
for(file in files){
  perpos <- which(strsplit(file, "")[[1]]==".")
  assign(gsub(" ","",substr(file, 1, perpos-1)),read.xport(file))
}
dr1tot_p <- rename(.data = dr1tot_p,
                   WTDR2D=WTDR2DPP)
dr2tot_p <- rename(.data = dr2tot_p,
                   WTDR2D=WTDR2DPP)
diet1 <- rbind(
  dr1tot_j[,c("SEQN","DR1TPROT","DR1TCARB","DR1TTFAT","DR1TSFAT","DR1TKCAL","WTDR2D")],
  dr1tot_p[,c("SEQN","DR1TPROT","DR1TCARB","DR1TTFAT","DR1TSFAT","DR1TKCAL","WTDR2D")],
  dr1tot_l[,c("SEQN","DR1TPROT","DR1TCARB","DR1TTFAT","DR1TSFAT","DR1TKCAL","WTDR2D")]) 
diet2 <- rbind(
  dr2tot_j[,c("SEQN","DR2TPROT","DR2TCARB","DR2TTFAT","DR2TSFAT","DR2TKCAL","WTDR2D")],
  dr2tot_p[,c("SEQN","DR2TPROT","DR2TCARB","DR2TTFAT","DR2TSFAT","DR2TKCAL","WTDR2D")],
  dr2tot_l[,c("SEQN","DR2TPROT","DR2TCARB","DR2TTFAT","DR2TSFAT","DR2TKCAL","WTDR2D")]) 

diet_dat <- full_join(diet1,diet2,by="SEQN")
## Pregnancy Data
# Manually set working directory, read data
files <- list.files(pattern="*.xpt")
for(file in files){
  perpos <- which(strsplit(file, "")[[1]]==".")
  assign(gsub(" ","",substr(file, 1, perpos-1)),read.xport(file))
}
pregnant1 <- rbind(
  demo_j[,c("SEQN","RIDEXPRG")],
  demo_p[,c("SEQN","RIDEXPRG")],
  demo_l[,c("SEQN","RIDEXPRG")]) 
pregnant2 <- rbind(
  ucpreg_j[,c("SEQN","URXPREG")],
  ucpreg_p[,c("SEQN","URXPREG")],
  ucpreg_l[,c("SEQN","URXPREG")]) 
pregnant3 <- rbind(
  rhq_j[,c("SEQN","RHD143")],
  rhq_p[,c("SEQN","RHD143")],
  rhq_l[,c("SEQN","RHD143")]) 

pregnant <- reduce(list(pregnant1, pregnant2, pregnant3),
                   full_join, by = "SEQN")
pregnant_dat <- rename(.data = pregnant,
                       Pregnancy_status = RIDEXPRG,
                       Urine_pregnancy_result =URXPREG,
                       Currently_pregnant =RHD143)

## Vitamin E Data
# Manually set working directory, read data
files <- list.files(pattern="*.xpt")
for(file in files){
  perpos <- which(strsplit(file, "")[[1]]==".")
  assign(gsub(" ","",substr(file, 1, perpos-1)),read.xport(file))
}

VE1 <- rbind(
  dr1tot_j[,c("SEQN","DR1TATOC","DR1TATOA")],
  dr1tot_p[,c("SEQN","DR1TATOC","DR1TATOA")],
  dr1tot_l[,c("SEQN","DR1TATOC","DR1TATOA")]) 
VE2 <- rbind(
  dr2tot_j[,c("SEQN","DR2TATOC","DR2TATOA")],
  dr2tot_p[,c("SEQN","DR2TATOC","DR2TATOA")],
  dr2tot_l[,c("SEQN","DR2TATOC","DR2TATOA")]) 

VE<-full_join(VE1,VE2,by="SEQN")
VE_dat <- rename(.data = VE,
                 VE1=DR1TATOC,
                 VE2=DR2TATOC,
                 AddVE1=DR1TATOA,
                 AddVE2=DR2TATOA)
# ####2. Data Merging####
RAW00 <- full_join(DEMO_dat,CAP_dat,by="SEQN")
RAW01 <- left_join(RAW00,Drink_dat,by="SEQN")
RAW02 <- left_join(RAW01,Liver_disease_dat,by="SEQN")
RAW03 <- left_join(RAW02,diabetes_disease_dat,by="SEQN")
RAW04 <- left_join(RAW03,BMIWC_dat,by="SEQN")
RAW05 <- left_join(RAW04,hypertension_dat,by="SEQN")
RAW06 <- left_join(RAW05,TG_dat,by="SEQN")
RAW07 <- left_join(RAW06,HDLC_dat,by="SEQN")
RAW08 <- left_join(RAW07,CRP_dat,by="SEQN")
RAW09 <- left_join(RAW08,PA_dat,by="SEQN")
RAW010 <- left_join(RAW09,smoke_dat,by="SEQN")
RAW011 <- left_join(RAW010,co_disease_dat,by="SEQN")
RAW012 <- left_join(RAW011,diet_dat,by="SEQN")
RAW013 <- left_join(RAW012,pregnant_dat,by="SEQN")
RAW014 <- left_join(RAW013,VE_dat,by="SEQN")

####3. Inclusion/Exclusion Criteria####
##Age >= 20
dat00 <- subset(RAW014,RAW014$Age>=20)
##Protein data must be available
dat01 <- subset(dat00, dat00$protein > 0)
###CAP information must be available
dat02 <- subset(dat01, dat01$CAP > 0)
###Exclude alcohol consumers
table(dat02$饮酒状态)
dat03 <- subset(dat02, dat02$饮酒状态 <1)
###Exclude other liver diseases
table(dat02$其他肝病状态)
dat04 <- subset(dat03, dat03$其他肝病状态 <1)

##Exclude pregnancy
table(dat04$怀孕状态)
dat05 <- subset(dat04, dat04$怀孕状态 ==2)
data <- dat05


#####4.1 Demographic Data Processing#####
#Education level
# education=DMDEDUC2, #Adults 20+
# 1	Less than 9th grade
# 2	9-11th grade (Includes 12th grade with no diploma)
# 3	High school graduate/GED or equivalent
# 4	Some college or AA degree
# 5	College graduate or above
# 7	Refused
# 9	Don't know
library(dplyr)
table(data$education,useNA = c("ifany"))

data$education <- ifelse(data$education == 1, 1, # <High school
                         ifelse(data$education == 2, 2, # Completed high school
                                ifelse(data$education %in% c(3, 4, 5), 3, NA))) # >High school
#Marital status
# 1	Married/Living with partner
# 2	Widowed/Divorced/Separated
# 3	Never married
# 77	Refused
# 99	Don't know
# .	Missing

table(data$Marry,useNA = c("ifany"))
data$Marry_new <- ifelse(data$Marry==1,1, #Married/Living with partner
                         ifelse(data$Marry %in% c(2,3,77,99),2,NA))##

table(data$Marry_new,useNA = c("ifany"))
##Race/Ethnicity
# 1	Mexican American
# 2	Other Hispanic
# 3	Non-Hispanic White
# 4	Non-Hispanic Black
# 5	Other Race - Including Multi-Racial
table(data$Race,useNA = c("ifany"))##No missing values
##Age (continuous variable)
##PIR (Poverty Income Ratio, continuous variable)
summary(data$PIR,useNA = c("ifany"))
##Gender
table(data$Gender,useNA = c("ifany"))
#1. Male, 2. Female
#####4.2 Outcome and Exposure Variables#####
#Exposure-Protein (continuous, no further processing needed)
#Outcome-MAFLD (binary)
table(data$MAFLD,useNA = c("ifany"))

##Covariates
#Diabetes
table(data$`Diabetes`,useNA = c("ifany"))
#0=No, 1=Yes
#BMI-continuous variable
#Hypertension
table(data$`Hypertension`,useNA = c("ifany"))
#0=No, 1=Yes
#Physical activity
table(data$Physical activity,useNA = c("ifany"))
#1. Inactive, 2. Moderate, 3. Vigorous, 4. Both moderate and vigorous
##Smoking_status
table(data$Smoking_status,useNA = c("ifany"))
#2. Current, 3. Never
#Sleep time (continuous)
#Sedentary time (continuous)
#Comorbidity
table(data$Comorbidity,useNA = c("ifany"))
#0=No, 1=Yes
#fibrosis
table(data$liverfibrosis,useNA = c("ifany"))


data <- data[,c()]
write.xlsx(data,"data_inclusion_exclusion.xlsx")

#################
###Re-import after inclusion/exclusion

data <- read.xlsx("./data_inclusion_exclusion.xlsx")
colSums(is.na(data))#Check missing values

# ####Missing value imputation
# install.packages('mice')
# library(mice)
# data1 <- data[,c("PIR"...)]##Education cannot be imputed, NA values all set to 1
# data_mice <- mice(data1,m=5,maxit = 50,method = 'pmm',seed=10)
# data_mice_complete <- mice::complete(data_mice)
# data <- data_mice_complete

####5. Statistical Analysis#####

#####5.1 Outcome Table####
library("compareGroups")


data$Protein_intake <- data$protein/data$BMXWT
data$Vitamin_E_intake <- data$TotalVE/data$BMXWT
data$Protein_level <- ifelse(data$Protein_intake<= 0.905, 1, 2)
table(data$Protein_level)
data$Vitamin_level <- ifelse(data$Vitamin_E_intake<= 0.098, 1, 2)
table(data$Vitamin_level)
data$group <- ifelse(
  data$Protein_level == 1 & data$Vitamin_level == 1, 1,
  ifelse(
    data$Protein_level == 1 & data$Vitamin_level == 2, 2,
    ifelse(data$Protein_level == 2 & data$Vitamin_level == 1, 3, 4)
  )
)

table(data$group)
data$group <- factor(data$group,levels = c(1,2,3,4),labels = c("Low Protein+Low Vitamin E","Low Protein+High Vitamin E","High Protein+Low Vitamin E","High Protein+High Vitamin E"))
table(data$group)
#Set labels
data$Gender <- factor(data$Gender,levels = c(1,2),labels = c("Male","Female"))
data$education <- factor(data$education,levels = c(1,2,3),labels = c("<High school","Completed high school",">High school"))
data$Race <- factor(data$Race,
                    levels = c(1,2,3,4,5),
                    labels = c("Mexican American","Other Hispanic","Non-Hispanic White","Non-Hispanic Black","Other Race"))
data$Marry_new <- factor(data$Marry_new,levels = c(1,2),labels = c("Married/Living with partner","Widowed/Divorced/Separated/Never married"))

data$Diabetes <- factor(data$Diabetes,levels = c(0,1),labels = c("No","Yes"))
data$Hypertension <- factor(data$Hypertension,levels = c(0,1),labels = c("No","Yes"))
data$Physical activity <- factor(data$Physical activity,levels = c(1,2,3,4),labels = c("Inactive","Moderate","Vigorous","Both moderate and vigorous"))
data$Smoking_status<- factor(data$Smoking_status,levels = c(1,2,3),labels = c("Former","Current","Never"))
data$Comorbidity<- factor(data$Comorbidity,levels = c(0,1),labels = c("No","Yes"))
data$MAFLD<- factor(data$MAFLD,levels = c(0,1),labels = c("Non_MAFLD","MAFLD"))
data$liverfibrosis <- factor(data$liverfibrosis,levels = c(0,1),labels = c("No","Yes"))
###PIR grouping
data$PIR <- ifelse(data$PIR<= 1, 1, #
                   ifelse(data$PIR <= 4.98, 2, 3 
                   ))

data$PIR <- factor(data$PIR,levels = c(1,2,3),labels = c("Low income","Middle income","High income"))
colnames(data)
###Add Age grouping
data$Age <- ifelse(data$Age<= 40, 1, ifelse(data$Age<= 60, 2,
                                            3))
data$Age <- factor(data$Age,levels = c(1,2,3),labels = c("20-40","41-60","＞60"))
#Baseline table (Table 1 in the article)
status_tab <- descrTable(MAFLD ~ group+Age + Gender + education +  Marry_new+Race+PIR
                         +Protein_intake+Vitamin_E_intake+Diabetes+BMI+Hypertension+Physical_activity+Smoking_status+sleeptime+Comorbidity,
                         show.all=T,
                         ref = 1,##First row as reference, continuous variables stratified
                         data = new_dat,
                         show.ratio = T) ##Calculate OR and HR
print(status_tab)
# export2word(status_tab, file='result.docx')

###Add protein stratification
data$Protein_stratification <- ifelse(data$Protein_intake<= 0.657, 1, 
                                      ifelse(data$Protein_intake<= 0.905, 2,
                                             ifelse(data$Protein_intake<= 1.178, 3,4)))
data$Protein_stratification <- factor(data$Protein_stratification,levels = c(1,2,3,4),labels = c("Q1","Q2","Q3","Q4"))
###Add Vitamin E stratification
data$VE_stratification <- ifelse(data$Vitamin_E_intake<= 0.0652, 1, 
                                 ifelse(data$Vitamin_E_intake<= 0.0979, 2,
                                        ifelse(data$Vitamin_E_intake<= 0.150, 3,4)))
data$VE_stratification <- factor(data$VE_stratification,levels = c(1,2,3,4),labels = c("Q1","Q2","Q3","Q4"))

new_dat <- subset(data, !is.na(data$Weight) & data$Weight != 0)
options(survey.lonely.psu = "adjust")
library(survey)
####Univariate Regression####
study_design <- svydesign(data=new_dat, 
                          id=~SDMVPSU, 
                          strata=~SDMVSTRA, 
                          weights=~Weight, nest=TRUE)


mod <- svyglm(MAFLD~group, study_design,family = quasibinomial)##MAFLD as outcome, group as predictor
summary(mod)
confint(mod)#Calculate confidence intervals directly

####Multivariate Regression Model####
#model1
#model2 Age
#model3 Age + education+Marry_new+Race+PIR+Diabetes+Hypertension+Physical activity+Smoking_status+Comorbidity, 
mod_mult <- svyglm(MAFLD~group + Age+education+Marry_new+Race+PIR+Diabetes+Hypertension+Physical activity+Smoking_status+Comorbidity
                   , study_design, family = quasibinomial)
summary(mod_mult)
OR <- exp(coef(mod_mult))
confint(mod_mult)#Calculate confidence intervals directly
exp(confint(mod_mult)) #Confidence intervals
####

#Stratification trend
new_dat$Protein_stratification <- ifelse(data$Protein_intake<= 0.657, 1, 
                                         ifelse(data$Protein_intake<= 0.905, 2,
                                                ifelse(data$Protein_intake<= 1.178, 3,4)))
new_dat$VE_stratification <- ifelse(data$Vitamin_E_intake<= 0.0652, 1, 
                                    ifelse(data$Vitamin_E_intake<= 0.0979, 2,
                                           ifelse(data$Vitamin_E_intake<= 0.150, 3,4)))
study_design <- svydesign(data=new_dat, 
                          id=~SDMVPSU, 
                          strata=~SDMVSTRA, 
                          weights=~Weight, nest=TRUE)

VE_stratification_Tmod3 <- svyglm(MAFLD~VE_stratification+ Age + education+Marry_new+Race+PIR+Diabetes+
                                    Hypertension+Physical activity+Smoking_status+Comorbidity, study_design,family = quasibinomial)

summary(VE_stratification_Tmod3)

######Sensitivity Analysis######
# 1. Data Preparation
# Fix factor level issues: Ensure all factor levels are valid R variable names
new_dat$MAFLD <- as.factor(new_dat$MAFLD)
levels(new_dat$MAFLD) <- make.names(levels(new_dat$MAFLD))  # Fix level names
new_dat$MAFLD <- factor(new_dat$MAFLD, levels = c("Non_MAFLD", "MAFLD"))
# 2. Data Splitting - Maintain MAFLD proportion in stratified sampling
set.seed(123)
train_indices <- createDataPartition(new_dat$MAFLD, p = 0.7, list = FALSE)
train_data <- new_dat[train_indices, ]
test_data <- new_dat[-train_indices, ]

# 3. Build Logistic Regression Model
model_formula <- MAFLD ~ group + Age+education+Marry_new+Race+PIR+Diabetes+Hypertension+Physical activity+Smoking_status+Comorbidity

# 4. Model Training and Cross-Validation
ctrl <- trainControl(method = "cv", 
                     number = 10,
                     classProbs = TRUE,  # Need probability predictions
                     summaryFunction = twoClassSummary,  # For classification metrics
                     savePredictions = TRUE)  # Save predictions for diagnostics

# Train logistic regression model
logit_model <- train(model_formula,
                     data = train_data,
                     method = "glm",
                     family = binomial(),
                     trControl = ctrl,
                     metric = "ROC")

# 5. Calculate C-index (equivalent to AUC)
# Get name of positive class
positive_class <- levels(train_data$MAFLD)[2]  # Second level is positive

# Training set
train_pred_prob <- predict(logit_model, newdata = train_data, type = "prob")[, positive_class]
train_cindex <- roc(response = train_data$MAFLD, predictor = train_pred_prob)$auc

# Validation set
test_pred_prob <- predict(logit_model, newdata = test_data, type = "prob")[, positive_class]
test_cindex <- roc(response = test_data$MAFLD, predictor = test_pred_prob)$auc

# 6. Output results
cat("Training set C-index (AUC):", round(train_cindex, 3), "\n")
cat("Validation set C-index (AUC):", round(test_cindex, 3), "\n")


# 7. Plot ROC curves
par(mfrow = c(1, 2))
plot(roc(train_data$MAFLD, train_pred_prob), main = "ROC curve of the training set")
plot(roc(test_data$MAFLD, test_pred_prob), main = "ROC curve of the validation set")
# Curve optimization

# Additional calibration curve: Evaluate match between predicted probabilities and actual risk
# Decision curve analysis: Demonstrate clinical utility of the model
# Variable importance analysis: Show predictors consistent with known biological mechanisms
# Get variable importance
var_importance <- varImp(logit_model)
print(var_importance)
plot(var_importance)
#Calibration curve
library(CalibrationCurves)
pdf("Calibration_Curves.pdf", width = 6, height = 6)
val.prob.ci.2(test_pred_prob, 
              as.numeric(test_data$MAFLD)-1, 
              smooth = "loess")
dev.off()
library(ggplot2)
library(CalibrationCurves)

#Decision curve analysis: Demonstrate clinical utility
library(rmda)
# Create copy of data for decision curve analysis
dca_data <- test_data

# Convert MAFLD to numeric variable (0 = healthy, 1 = diseased)
dca_data$MAFLD_numeric <- ifelse(dca_data$MAFLD == "MAFLD", 1, 0)

# Check conversion results
table(dca_data$MAFLD, dca_data$MAFLD_numeric)

# Run decision curve analysis
dca_result <- decision_curve(MAFLD_numeric ~ group + Age+education+Marry_new+Race+PIR+Diabetes+Hypertension+Physical activity+Smoking_status+Comorbidity,
                             data = dca_data,
                             family = binomial(link = "logit"),
                             thresholds = seq(0, 0.5, by = 0.01),  # Set threshold range
                             policy = "opt-in")  # Assume screening scenario

# Plot decision curve
plot_decision_curve(dca_result, 
                    curve.names = "MAFLD Prediction Model",
                    cost.benefit.axis = FALSE,
                    confidence.intervals = FALSE,  # Omit CI for clarity
                    standardize = TRUE) +          # Show net benefit (standardized)
  ggtitle("Decision Curve Analysis for MAFLD Prediction Model") +
  theme_minimal()
plot_decision_curve(dca_result, 
                    curve.names = c("Prediction Model", "Intervene All", "Intervene None"),
                    cost.benefit.axis = TRUE,
                    confidence.intervals = TRUE,  # Add confidence intervals
                    standardize = TRUE) +
  labs(title = "Decision Curve for MAFLD Prediction Model", 
       x = "Risk Threshold", 
       y = "Standardized Net Benefit")
# Calculate net benefit at key threshold points
net_benefit_table <- summary(dca_result, measure = "NB")

# 20% threshold
threshold_20 <- net_benefit_table[which.min(abs(net_benefit_table$thresholds - 0.20)), ]
cat("Net benefit at 20% risk threshold:", threshold_20$model)

# 30% threshold
threshold_30 <- net_benefit_table[which.min(abs(net_benefit_table$thresholds - 0.30)), ]
cat("Net benefit at 30% risk threshold:", threshold_30$model)
# Use model-predicted probabilities for clinical decisions
test_data$pred_risk <- predict(logit_model, newdata = test_data, type = "prob")[,2]

# Set clinical decision threshold (e.g., 20%)
decision_threshold <- 0.20
test_data$decision <- ifelse(test_data$pred_risk > decision_threshold, 
                             "Recommend screening", 
                             "Do not recommend screening")

# Calculate decision results
table(test_data$decision)

###RCS Curves####
#RCS analysis
source("./rcs_new.R")
library("rms")
library(dplyr)
fit_RCS <- svyglm(MAFLD~rcs(Protein_intake,3) + Age+education+Marry_new+Race+PIR+Diabetes+Hypertension+Physical activity+Smoking_status+Comorbidity,study_design,family = quasibinomial)
test_PLOT <- get_rcs(fit_RCS)
# nknots:  3 ( take in )  (P ovarall: 0 ; NL-Pvalue: 0.0325 )
# Protein_intake reference: median (0.873512747875354)
library("ggplot2")
ggplot() + 
  geom_line(data=test_PLOT, aes(Protein_intake, yhat), linetype=1, linewidth=1, alpha=0.9, colour="#EFA484") + 
  geom_ribbon(data=test_PLOT, aes(Protein_intake, ymin = lower, ymax = upper), alpha=0.4, fill="#FDCF9E") + 
  geom_hline(yintercept=1, linetype=2, linewidth=1, colour="black") + 
  geom_vline(xintercept=0.874, linetype=2, linewidth=1, colour="black") + 
  theme_classic() + 
  labs(x="Protein intake(g/kg/day)", y="OR (95% CI)") + 
  theme(
    axis.title = element_text(family = "serif", size = 16, lineheight = 1),  # Axis title font size
    axis.text = element_text(family = "serif", face = "bold", color = "black", size = 14),  # Axis text
    plot.title = element_text(family = "serif", size = 18, face = "bold", hjust = 0.5) # Title style
    
  )

ggsave("protein_plot.png", width = 10, height = 6)  # Set appropriate dimensions

ggsave("protein_plot.pdf", width = 10, height = 6) 


fit_RCS2 <- svyglm(MAFLD~rcs(Vitamin_E _ntake,3)+ Age+education+Marry_new+Race+PIR+Diabetes+Hypertension+Physical activity+Smoking_status+Comorbidity,study_design,family = quasibinomial)
test_PLOT <- get_rcs(fit_RCS2)
########## model:  fit  ##########
# nknots:  3 ( take in )  (P ovarall: 0 ; NL-Pvalue: 0 )
# Vitamin_E _ntake reference: median (0.095631067961165)
library("ggplot2")

ggplot() + 
  geom_line(data=test_PLOT, aes(Vitamin_E _ntake, yhat), linetype=1, linewidth=1, alpha=0.9, colour="#EFA484") + 
  geom_ribbon(data=test_PLOT, aes(Vitamin_E _ntake, ymin = lower, ymax = upper), alpha=0.4, fill="#FDCF9E") + 
  geom_hline(yintercept=1, linetype=2, linewidth=1, colour="black") + 
  geom_vline(xintercept=0.096, linetype=2, linewidth=1, colour="black") + 
  theme_classic() + 
  labs(x="Vitamin E intake(mg/kg/day)", y="OR (95% CI)") + 
  theme(
    axis.title = element_text(family = "serif", size = 16, lineheight = 1),  # Axis title font size
    axis.text = element_text(family = "serif", face = "bold", color = "black", size = 14),  # Axis text
    plot.title = element_text(family = "serif", size = 18, face = "bold", hjust = 0.5)  # Title style
  )
ggsave("vitaminE_plot.png", width = 10, height = 6)  # Set appropriate dimensions

ggsave("vitaminE_plot.pdf", width = 10, height = 6) 

#####Mendelian Randomization Part#####
library(ieugwasr)
library(TwoSampleMR)
library(data.table)
library(dplyr)
## Extract vitamin E data, exposure II: (IEU online data)
exposure_dat <- extract_instruments("met-a-571", clump = T,p1=1e-06,
                                    opengwas_jwt =ieugwasr::get_opengwas_jwt())

# ###Extract protein data from local file
library(openxlsx)
dat_protein <- read.xlsx("",sheet="Sheet1")###Read protein SNP data

exposure_dat <- format_data(dat_protein, type = "exposure",
                            snp_col = "SNPID",
                            beta_col = "β",
                            se_col = "SE",
                            eaf_col = "EAF",
                            effect_allele_col = "EA",
                            other_allele_col = "non-EA",
                            pval_col = "P(2GC)")
exposure_dat$exposure <- "relative protein intake"
exposure_dat$samplesize.exposure <- "160"
#check the weak instruments assumption, calculate the F statistics
#F < 10 is usually considered to be weak
#If the GWAS trait was standardized (mean=0, var=1), R2 = 2 × MAF × (1−MAF) × beta^2;
#ref : https://journals.plos.org/plosone/article/file?type=supplementary&id=info:doi/10.1371/journal.pone.0120758.s001
outcome_dat <- extract_outcome_data(snps=exposure_dat$SNP, outcomes = "ebi-a-GCST90091033",
                                    proxies = T, 
                                    rsq = 0.8, 
                                    align_alleles = 1, 
                                    palindromes = 1, 
                                    maf_threshold = 0.42,
                                    opengwas_jwt =ieugwasr::get_opengwas_jwt()) 

## MR analysis
# Harmonise the exposure and outcome data
dat <- harmonise_data(exposure_dat, outcome_dat)
# Perform MR
res_MR <- mr(dat,method_list = c("mr_ivw","mr_weighted_median", "mr_egger_regression"))
# generate OR
res_MR <- generate_odds_ratios(res_MR)
##heterogeneity test
res_heter <- mr_heterogeneity(dat, method_list = c("mr_ivw"))
## MR-egger intercept
res_pleiotropy <- mr_pleiotropy_test(dat)
## MR PRESSO test 
set.seed(1234)
res_presso <- run_mr_presso(dat, NbDistribution = 1000, SignifThreshold = 0.05)
names(res_presso) <- paste0(attributes(res_presso)$exposure," on ",attributes(res_presso)$outcome)

res_presso_summary <- list()
for (item in names(res_presso)){
  global_P=res_presso[[item]]$`MR-PRESSO results`$`Global Test`$Pvalue
  outlier_test <- res_presso[[item]]$`MR-PRESSO results`$`Outlier Test`
  snp_idx <- rownames(outlier_test)[outlier_test$Pvalue!=1] #remove SNPs with p<1
  outlier_snp <- dat[snp_idx,]$SNP
  res_presso_summary[[item]] <- list(global_P=global_P,
                                     snp_idx=snp_idx,
                                     outlier_snp=outlier_snp)
}
res_presso_summary <- as.data.frame(do.call(rbind, res_presso_summary))

## Leave one out analysis
res_leaveoneout <- mr_leaveoneout(dat)
p_leaveoneout <- mr_leaveoneout_plot(res_leaveoneout)
p_leaveoneout$`Asthma_childhood<12.bipolar`

##scatter plot 
p_scatter <- mr_scatter_plot(res_MR, dat)
p_scatter$`Asthma_childhood<12.bipolar`
#######Paper Figures####
###
p1 <- p_scatter$`ebi-a-GCST90026118.ebi-a-GCST90091033` + theme_bw() + scale_color_lancet() ###Vitamin E plot
p1$labels$y <- "SNP effect on MAFLD"
p1$labels$x <- "SNP effect on vitamin E"
p1
D1 <-  p_leaveoneout$`ebi-a-GCST90026118.ebi-a-GCST90091033` + theme_bw() + scale_color_lancet() 
D1$labels$x <- "MR leave one out sensitivity analysis for 
 vitamin E on MAFLD"

p2 <- p_scatter$`DWetKw.ebi-a-GCST90091033` + theme_bw() + scale_color_lancet() ###Protein plot
p2$labels$y <- "SNP effect on MAFLD"
p2$labels$x <- "SNP effect on relative protein intake"
p2
D2 <-  p_leaveoneout$`DWetKw.ebi-a-GCST90091033` + theme_bw() + scale_color_lancet() 
D2$labels$x <- "MR leave one out sensitivity analysis for 
 relative protein intake on MAFLD"
D2
plot1 <- ggarrange(p1,p2,labels = c("A","B"), nrow = 1, ncol = 2, common.legend = T)

ggsave("fig_vitaminE.1.pdf", plot = plot1, width = 7.2, height = 4)
dev.off()
plot1
plot2 <- ggarrange(D1,labels = c("C"), nrow = 1, ncol = 2, common.legend = T)

ggsave("fig_vitaminE_leaveoneout.1.pdf", plot = plot2, width = 7.2, height = 4)
dev.off()
plot2

####SMR Analysis####

#Colocalization analysis

CA11 <- data.table::fread("path")####Download CA11_pQTL data from https://download.decode.is/form/folder/proteomics
out <- data.table::fread("path")####Download MAFLD data from https://gwas.mrcieu.ac.uk/
colnames(out)
colnames(CA11)
merge<-merge(CA11,out,by.x = "rsids",by.y = "rsids")
library(dplyr)
# Create esd file
esd <- gwas_summary[, c(1, 4, 2, 5, 6, 12, 7, 10, 8)]
colnames(esd) <- c('Chr', 'SNP', 'Bp', 'A1', 'A2', 'Freq', 'Beta', 'se', 'p')
colSums(is.na(esd))#Check missing values
esd <- esd[!is.na(esd$SNP), ]  # Return all rows where SNP column is not missing
# sum(is.na(esd$SNP))  # Return total number of missing values in SNP column
nrow(esd)
esd$Chr = substr(esd$Chr, 4, nchar(esd$Chr))##Keep only values after the 4th character
head(esd)
##SMR results


#########Colocalization plot creation process##############


library(locuscomparer)
library(data.table)
library(dplyr)


df1=data.table::fread("path")####Download CA11_pQTL data from https://download.decode.is/form/folder/proteomics

library(data.table)

colnames(df1)
df1=data.frame(SNP=df1$rsids,chrom=substr(df1$Chrom,4,5),
               pos=df1$Pos,A1=df1$effectAllele,A2=df1$otherAllele,beta=df1$Beta,
               se=df1$SE,
               MAF=df1$ImpMAF,
               p=df1$Pval,
               N=df1$N)

df2=data.table::fread("path")####Download MAFLD data from https://gwas.mrcieu.ac.uk/
head(df2)
df2=data.frame(SNP=df2$rsids,chrom=df2$`#chrom`,
               pos=df2$pos,A1=df2$alt,
               A2=df2$ref,beta=df2$beta,se=df2$sebeta,p=df2$pval)

# GWAS data filtering
gwas_filtered <- df1 %>% 
  dplyr::filter(chrom == 19) %>%  # Assuming chromosome column named CHR
  dplyr::select(SNP, p) %>% 
  dplyr::rename(rsid = SNP, pval = p)

gwas_filtered$rsid <- sapply(strsplit(gwas_filtered$rsid, ","), function(x) x[1]) ###Keep only one SNP per row
gwas_filtered <- gwas_filtered[!is.na(gwas_filtered$rsid), ]##Remove empty cells
colSums(is.na(gwas_filtered ) )
# pQTL data filtering
pqtl_filtered <- df2 %>% 
  dplyr::select(SNP, p) %>% 
  dplyr::rename(rsid = SNP, pval = p) %>% 
  dplyr::mutate(rsid = sapply(strsplit(rsid, ","), function(x) x[1])) %>% 
  dplyr::filter(!is.na(rsid)) %>% 
  dplyr::filter(pval > 1e-03)  # Additional filtering condition
colSums(is.na(pqtl_filtered) )


pdf("MAFLD_CA11.pdf",7,6)
locuscompare(in_fn1 = gwas_filtered,                
             in_fn2 = pqtl_filtered,      
             title1 = 'CA11',                   
             title2 = 'MAFLD',snp = "rs2303147")###Display specific SNP

dev.off()

########Forest plot creation
setwd("path")

library(forestploter)
library(openxlsx)
df_forest<-read.xlsx("path/mr_result.xlsx",sheet = "MR_forest_plot")
#Replace NA with empty string
df_forest[] <- lapply(df_forest, function(x) {
  x[is.na(x)] <- ""
  return(x)
})
#Convert to numeric format
df_forest$or <- as.numeric(df_forest$or)
df_forest$or_lci95 <- as.numeric(df_forest$or_lci95)
df_forest$or_uci95 <- as.numeric(df_forest$or_uci95)
colnames(df_forest)
# Modify column names to add line breaks
colnames(df_forest)[colnames(df_forest) == "MR Egger Intercept"] <- "MR Egger\nIntercept"
colnames(df_forest)[colnames(df_forest) == "MR Egger Intercept Pvalue"] <- "MR Egger\nInt. Pvalue"

# Set blank column for forest plot
df_forest$` ` <- paste(rep(" ", 10), collapse = " ")

# Create forest plot theme
tm <- forest_theme(
  base_size = 6,
  graph.pos = 7,  # Forest plot position adjusted to column 7
  ci_pch = 21,
  ci_col = "#00A1D5FF",
  ci_fill = "#79AF97FF",
  ci_alpha = 0.9,
  ci_lty = 1,
  ci_lwd = 1.5,
  ci_Theight = 0,
  refline_lwd = 1,
  refline_lty = "dashed",
  refline_col = "#B24745FF"
)

# Create forest plot object
pt <- forest(
  df_forest[, c(
    "Exposure", "Outcome", "nSNP", "Beta", "Se", "Pvalue", 
    " ",  # Forest plot position
    "OR (95% CI)", 
    "Heter Pvalue", 
    "MR Egger\nIntercept", 
    "MR Egger\nInt. Pvalue", 
    "FDR"
  )],
  est = df_forest$or,
  lower = df_forest$or_lci95,
  upper = df_forest$or_uci95,
  ci_column = 7,  # Forest plot in column 7
  ref_line = 1,
  xlim = c(0.4, 2),
  ticks_at = c(0.4, 1.2, 2),  # Add tick points
  theme = tm
)

# Save image
ggsave("forest_MR.pdf", 
       plot = pt, 
       width = 7,   # 183mm = 7.2 inches
       height = 1.3,    # Adjust height based on number of rows
       units = "in")


####SMR Forest Plot
#### SMR Forest Plot
df_forest <- read.xlsx("path/mr_result.xlsx", sheet = "SMR_forest_plot")

# Replace NA with empty string
df_forest[] <- lapply(df_forest, function(x) {
  x[is.na(x)] <- ""
  return(x)
})

# Convert to numeric format
df_forest$or <- as.numeric(df_forest$or)
df_forest$or_lci95 <- as.numeric(df_forest$or_lci95)
df_forest$or_uci95 <- as.numeric(df_forest$or_uci95)

# Fix character encoding: Replace en dash with hyphen
df_forest$`OR (95% CI)` <- gsub("–", "-", df_forest$`OR (95% CI)`)

# Set blank column for forest plot
df_forest$` ` <- paste(rep(" ", 10), collapse = " ")

# Create forest plot theme (ensure tm is defined)
tm <- forest_theme(
  base_size = 6,
  graph.pos = 7,
  ci_pch = 21,
  ci_col = "#00A1D5FF",
  ci_fill = "#79AF97FF",
  ci_alpha = 0.9,
  ci_lty = 1,
  ci_lwd = 1.5,
  ci_Theight = 0,
  refline_lwd = 1,
  refline_lty = "dashed",
  refline_col = "#B24745FF"
)
colnames(df_forest)
# Create forest plot object
pt <- forest(
  df_forest[, c(
    "Exposure", "Outcome", "SNP", "Beta_SMR", "Se_SMR", 
    " ", # Forest plot position
    "OR (95% CI)","Pval_SMR", "Pvalue_HEIDI"
  )],
  est = df_forest$or,
  lower = df_forest$or_lci95,
  upper = df_forest$or_uci95,
  ci_column = 6,  # Forest plot in column 7
  ref_line = 1,
  xlim = c(0.2, 1.2),
  ticks_at = c(0.2, 0.7, 1.2),
  theme = tm
)

# Save image - adjust height as appropriate
ggsave("forest_SMR.pdf", 
       plot = pt, 
       width = 7,   # 183mm = 7.2 inches
       height = 0.6,  # Dynamically adjust height based on number of rows
       units = "in")

