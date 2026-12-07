# Baseline_WP2_2.R
# Script to analyse data for WP2_2 of the REDUCE HF project
# KSTaylor

rm(list=ls()) 


today=Sys.Date()


#install.packages("tableone")

# Load packages
library(lubridate)
library(dplyr)
#library(tableone)
library(feather)
library(readr)
library(here)
library(fs)
library(gtsummary)

dir_create(here::here("output", "wp2_2"), recurse = TRUE)
dir_create(here::here("output", "wp2_2", "checks"), recurse = TRUE)
dir_create(here::here("output", "wp2_2", "tables"), recurse = TRUE)


#variable is df$NT

# COVID
df <- read_feather(here::here("output", "file4analysisWP2_2_COVID.feather"))
#df <- read_feather(here::here("analysis", "dummy data", "dummyWP2.feather"))

COVID <- 1
# Post_COVID
#df <- read_feather(here::here("test", "file4analysisWP2_2_postCOVID.feather"))
#COVID <- 0

Vars <- c("age", "sex",  "ethnicity_cat", "smoking","ihd", "copd","sbp","dbp",
          "cholesterol", "hypertension", "ckd", "obesity", "diabetes", "deprived", 
          "homeless", "carehome", "LD", "housebound", "NT2HF", 
          "substance_abuse", "smi", "non_english_sp", "NT2HF_cat")
convar <- c("age", "sbp", "dbp","cholesterol", "NT2HF")
FactorVars <-  c("sex", "ethnicity_cat","smoking", "ihd", "copd", 
                 "hypertension", "ckd", "obesity", "deprived", 
                 "homeless", "carehome", "LD", "housebound", 
                 "substance_abuse", "smi", "non_english_sp","NT2HF_cat")

# QUERY To add MLTCs

# Check distributions of continuous variables

df1 <- subset(df, NT==1) 
nrow(df1)

# Using TableOne - not available in OS
# Table <- CreateTableOne(vars=convar, strata="sex", data=df1)
# tab1 <- print(Table, quote=FALSE, smd=F, nonnormal=convar,minMax=TRUE)
# write.csv(tab1,here::here("output", "wp2_2", "checks", paste0("check_WP2_2, COVID_",COVID,"_",Sys.Date(),".csv")))          


# Using gtsummary
Table <- tbl_summary(
  df1, include=c(age, ethnicity_cat, smoking,ihd,copd,sbp,dbp,
                 cholesterol, hypertension, ckd,obesity, diabetes, deprived, 
                 homeless, carehome, LD, housebound, NT2HF,NT2HF_cat,
                 substance_abuse, smi, non_english_sp), 
  by= sex, 
  missing="no"
)


tab_df<-as_tibble(Table)
write.csv(tab_df,here::here("output", "wp2_2", "checks", paste0("check_WP2_2, COVID_",COVID,"_",Sys.Date(),".csv")))


# Too slow

# Table %>%
#   as_gt() %>%
#   gt::gtsave(here::here("output", "wp2_2", "tables", paste0("check_WP2_2, COVID_",COVID,"_",Sys.Date(),".docx")))


# All have NT==1
df1 <- subset(df, NT==1) 
df2 <- subset(df, NT==1 & copd==1)
df3 <- subset(df, NT==1 & copd==0)
df4 <- subset(df, NT==1 & hypertension==1)
df5 <- subset(df, NT==1 & hypertension==0)
df6 <- subset(df, NT==1 & diabetes==1)
df7 <- subset(df, NT==1 & diabetes==0)
df8 <- subset(df, NT==1 & deprived=="Bottom quintile")
df9 <- subset(df, NT==1 & deprived=="Not deprived")
df10 <- subset(df, NT==1 & obesity==1)
df11 <- subset(df, NT==1 & obesity==0)

table(df$NT)          
nrow(df)
datasets <- list(df1=df1, 
                 df2=df2, 
                 df3=df3, 
                df4=df4,
                df5=df5,
                df6=df6,
                df7=df7,
                df8=df8,
                 df9=df9,
                df10=df10,
                 df11=df11
                  )


for (nm in names(datasets)) {
  
  dat <- datasets[[nm]]
  Table <- tbl_summary(
    dat, include=c(age, ethnicity_cat, smoking,ihd,copd,sbp,dbp,
                   cholesterol, hypertension, ckd,obesity, diabetes, deprived, 
                   homeless, carehome, LD, housebound, NT2HF,NT2HF_cat,
                   substance_abuse, smi, non_english_sp),
    by= sex, 
    missing="no"
  )
  
  
  tab_df<-as_tibble(Table)
  write.csv(tab_df,here::here("output", "wp2_2", "checks", paste0(nm,"check_WP2_2, COVID_",COVID,"_",Sys.Date(),".csv")))
  
  
  # too slow 
  
  # Table %>%
  #   as_gt() %>%
  #   gt::gtsave(here::here("output", "wp2_2", "tables", paste0(nm, "check_WP2_2, COVID_",COVID,"_",Sys.Date(),".docx")))
}


# Using TableOne
# for (nm in names(datasets)) {
#   
#   dat <- datasets[[nm]]
# # includeNA=TRUE includes NA as a regular factor level and not missing
#   
#   Table <- CreateTableOne(vars=Vars, strata="sex", factorVars = FactorVars, data=dat,
#                           test=FALSE, smd=F)
#   tab1 <- print(Table, quote=FALSE, smd=F, nonnormal=convar,cramVars="sex")
#   
#   write.csv(tab1,here::here("output", "wp2_2", "tables", paste0(nm,"_baseline table WP2_2, COVID_",COVID,"_",Sys.Date(),".csv"))            )
#   
# }





