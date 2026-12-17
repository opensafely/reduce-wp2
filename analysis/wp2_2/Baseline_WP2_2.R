# Baseline_WP2_2.R
# Script to analyse data for WP2_2 of the REDUCE HF project
# KSTaylor

rm(list=ls()) 

today=Sys.Date()

# Load packages
library(lubridate)
library(dplyr)
library(arrow)
library(readr)
library(here)
library(fs)
library(gtsummary)
library(tidyverse)

dir_create(here::here("output", "wp2_2"), recurse = TRUE)
dir_create(here::here("output", "wp2_2", "checks"), recurse = TRUE)
dir_create(here::here("output", "wp2_2", "Btables"), recurse = TRUE)


#variable is df$NT

# COVID
df <- read_feather(here::here("output", "file4analysisWP2_2_COVID.feather"))
#df <- read_feather(here::here("analysis", "dummy data", "dummyWP2.feather"))

COVID <- 1
# Post_COVID
#df <- read_feather(here::here("test", "file4analysisWP2_2_postCOVID.feather"))
#COVID <- 0

df <- df %>%
  mutate(diag = factor(diag,
                       levels = c(0, 1),
                       labels = c("noHF", "HF")))

Vars <- c("age", "sex",  "ethnicity_cat", "smoking","ihd", "copd","sbp","dbp","diag",
          "cholesterol", "hypertension", "ckd", "obesity", "diabetes", "deprived", 
          "homeless", "carehome", "LD", "housebound", "NT2HF", 
          "substance_abuse", "smi", "non_english_sp", "NT2HF_cat")
convar <- c("age", "sbp", "dbp","cholesterol", "NT2HF")
FactorVars <-  c("sex", "ethnicity_cat","smoking", "ihd", "copd", "diag",
                 "hypertension", "ckd", "obesity", "deprived", 
                 "homeless", "carehome", "LD", "housebound", 
                 "substance_abuse", "smi", "non_english_sp","NT2HF_cat")




# For tables in simplest forms, create functions
# Continuous
summarise_continuous <- function(data, population) {
  
  bind_rows(lapply(convar, function(v) {
    
    overall <- data %>%
      summarise(
        n_total = n(),
        n = sum(!is.na(.data[[v]])),
        missing = sum(is.na(.data[[v]])),
        mean = mean(.data[[v]], na.rm = TRUE),
        sd = sd(.data[[v]], na.rm = TRUE),
        
        qs = list(quantile(
          .data[[v]],
          probs = c(0.25, 0.50, 0.75),
          na.rm = TRUE,
          names = FALSE
        )),
        q1 = qs[[1]][1],
        median = qs[[1]][2],
        q3 = qs[[1]][3]
        
      ) %>%
      mutate(diag = "Overall")
    
    by_diag <- data %>%
      group_by(diag) %>%
      summarise(
        n_total = n(),
        n = sum(!is.na(.data[[v]])),
        missing = sum(is.na(.data[[v]])),
        mean = mean(.data[[v]], na.rm = TRUE),
        sd = sd(.data[[v]], na.rm = TRUE),
        
        qs = list(quantile(
          .data[[v]],
          probs = c(0.25, 0.50, 0.75),
          na.rm = TRUE,
          names = FALSE
        )),
        
        q1 = qs[[1]][1],
        median = qs[[1]][2],
        q3 = qs[[1]][3],
        
        
        .groups = "drop"
      ) %>%
      select(-qs) %>%
      mutate(diag = as.character(diag))
    
    bind_rows(overall, by_diag) %>%
      select(-qs) %>%
      mutate(
        population = population,
        variable = v
      ) %>%
      select(population, variable, diag, everything())
    
  }))
}
# Categorical
summarise_categorical <- function(data, population) {
  
  bind_rows(lapply(FactorVars, function(v) {
    
    overall <- data %>%
      transmute(level = as.character(.data[[v]])) %>%
      count(level, name = "n") %>%
      mutate(diag = "Overall")
    
    by_diag <- data %>%
      transmute(
        diag = as.character(diag),
        level = as.character(.data[[v]])
      ) %>%
      count(diag, level, name = "n")
    
    bind_rows(overall, by_diag) %>%
      complete(diag,level, fill = list(n = 0)) %>%
      group_by(diag) %>%
      mutate(
        n_total = sum(n),
        n_nonmissing = sum(n[!is.na(level)]),
        n_missing = sum(n[is.na(level)]),
        pct_total = if_else(
          n_total > 0,
          100 * n / n_total,
          NA_real_
        ),
        pct_nonmissing = if_else(
          is.na(level) | n_nonmissing == 0,
          NA_real_,
          100 * n / n_nonmissing
        )
      ) %>%
      ungroup() %>%
      mutate(
        population = population,
        variable = v,
        n_pct = sprintf("%s (%.1f%%)", n, pct_nonmissing)
      ) %>%
      select(population, variable, diag, everything())
    
  }))
}

# Subgroups 

subgroups <- list(
  "All patients" = quote(NT==1),
  "With diabetes" = quote(NT==1 & diabetes == 1),
  "No diabetes" = quote(NT==1 & diabetes == 0),
  "Hypertensive" = quote(NT==1 & hypertension == 1),
  "Not hypertensive" = quote(NT==1 & hypertension == 0),
  "Deprived" = quote(NT==1 & deprived=="Bottom quintile"),
  "Not deprived" = quote(NT==1 & deprived=="Not deprived"),
  "With obesity" = quote(NT==1 & obesity==1),
  "No obesity" = quote(NT==1 & obesity==0)
)




continuous_results <- list()
categorical_results <- list()
sample_sizes <- list()

for (g in names(subgroups)) {
  
  message("Processing: ", g)
  
  # Select subgroup
  dat <- df%>%
    filter(!!subgroups[[g]])
  
  # Continuous variables
  continuous_results[[g]] <- summarise_continuous(dat, g)
  
  # Categorical variables
  categorical_results[[g]] <- summarise_categorical(dat, g)
  
  # Sample sizes
  sample_sizes[[g]] <- bind_rows(
    tibble(diag = "Overall", n = nrow(dat)),
    dat %>%
      count(diag) %>%
      mutate(diag = as.character(diag))
  ) %>%
    mutate(population = g)
  
  # Remove subgroup dataset from memory
  rm(dat)
  gc()
}

# Combine results
continuous_all <- bind_rows(continuous_results)
categorical_all <- bind_rows(categorical_results)
# Sex is included in FactorVars as well as stratification variable. Want to keep as is for using TableOne.
# Edit here
categorical_all <- categorical_all %>%
  filter(variable != "diag")
sample_sizes_all <- bind_rows(sample_sizes)


# Format continuous results
# continuous_all <- continuous_all %>%
#   mutate(
#     mean_sd = sprintf("%.1f (%.1f)", mean, sd),
#     median_iqr = sprintf("%.1f (%.1f–%.1f)", median, q1, q3)
#   )

continuous_all <- continuous_all %>%
  mutate(
    across(
      c(mean, sd, q1, median, q3),
      ~ round(.x, 1)
    )
  )

categorical_all <- categorical_all %>%
  mutate(
    across(
      c(pct_total, pct_nonmissing),
      ~ round(.x, 1)
    )
  )


# Checks
# Check for remaining list columns
any(sapply(continuous_all, is.list))

# Check sample sizes by population and diag
print(sample_sizes_all, n = Inf)

# Check continuous statistics
head(continuous_all)

# Check categorical statistics
head(categorical_all)



write.csv(continuous_all,here::here("output", "wp2_2", "Btables", paste0("continuous_summary, COVID_",COVID,"_",Sys.Date(),".csv")), row.names=FALSE)
write.csv(categorical_all,here::here("output", "wp2_2", "Btables", paste0("categorical_summary, COVID_",COVID,"_",Sys.Date(),".csv")), row.names=FALSE)
write.csv(sample_sizes_all,here::here("output", "wp2_2", "Btables", paste0("sample_sizes, COVID_",COVID,"_",Sys.Date(),".csv")), row.names=FALSE)

# # to compare simple code with TableOne
# #install.packages("tableone")
# library(tableone)
# 
# df1 <- subset(df, NT==1)
# nrow(df1)
# 
# Table <- CreateTableOne(vars=Vars, strata="diag", factorVars = FactorVars, data=df1,
#                         test=FALSE, smd=F)
# tab1 <- print(Table, quote=FALSE, smd=F, nonnormal=convar,cramVars="sex")
# 
# write.csv(tab1,here::here("output", "wp2_2", "Btables", paste0("check_WP2_1, COVID_",COVID,"_",Sys.Date(),".csv")))
# 

# # Check distributions of continuous variables using gtsummary - too slow
# 
# df1 <- subset(df, NT==1) 
# nrow(df1)
# 
# Table <- tbl_summary(
#   df1, include=c(age, ethnicity_cat, smoking,ihd,copd,sbp,dbp,
#                  cholesterol, hypertension, ckd,obesity, diabetes, deprived, 
#                  homeless, carehome, LD, housebound, NT2HF,NT2HF_cat,
#                  substance_abuse, smi, non_english_sp), 
#   by= diag, 
#   missing="no"
# )
# 
# 
# tab_df<-as_tibble(Table)
# write.csv(tab_df,here::here("output", "wp2_2", "checks", paste0("check_WP2_2, COVID_",COVID,"_",Sys.Date(),".csv")))


# # Too slow
# 
# # Table %>%
# #   as_gt() %>%
# #   gt::gtsave(here::here("output", "wp2_2", "Btables", paste0("check_WP2_2, COVID_",COVID,"_",Sys.Date(),".docx")))

# 
# for (nm in names(datasets)) {
#   
#   dat <- datasets[[nm]]
#   Table <- tbl_summary(
#     dat, include=c(age, ethnicity_cat, smoking,ihd,copd,sbp,dbp,
#                    cholesterol, hypertension, ckd,obesity, diabetes, deprived, 
#                    homeless, carehome, LD, housebound, NT2HF,NT2HF_cat,
#                    substance_abuse, smi, non_english_sp),
#     by= diag, 
#     missing="no"
#   )
#   
#   
#   tab_df<-as_tibble(Table)
#   write.csv(tab_df,here::here("output", "wp2_2", "checks", paste0(nm,"check_WP2_2, COVID_",COVID,"_",Sys.Date(),".csv")))
#   
# 
#   # too slow
# 
#   # Table %>%
#   #   as_gt() %>%
#   #   gt::gtsave(here::here("output", "wp2_2", "Btables", paste0(nm, "check_WP2_2, COVID_",COVID,"_",Sys.Date(),".docx")))
# }



# # Using TableOne not available in OS

# # All have NT==1
# df1 <- subset(df, NT==1) 
# df2 <- subset(df, NT==1 & copd==1)
# df3 <- subset(df, NT==1 & copd==0)
# df4 <- subset(df, NT==1 & hypertension==1)
# df5 <- subset(df, NT==1 & hypertension==0)
# df6 <- subset(df, NT==1 & diabetes==1)
# df7 <- subset(df, NT==1 & diabetes==0)
# df8 <- subset(df, NT==1 & deprived=="Bottom quintile")
# df9 <- subset(df, NT==1 & deprived=="Not deprived")
# df10 <- subset(df, NT==1 & obesity==1)
# df11 <- subset(df, NT==1 & obesity==0)
# 
# table(df$NT)          
# nrow(df)
# datasets <- list(df1=df1, 
#                  df2=df2, 
#                  df3=df3, 
#                 df4=df4,
#                 df5=df5,
#                 df6=df6,
#                 df7=df7,
#                 df8=df8,
#                  df9=df9,
#                 df10=df10,
#                  df11=df11
#                   )


# Check distributions of continuous variables -

# Using TableOne - not available in OS
# Table <- CreateTableOne(vars=convar, strata="diag", data=df1)
# tab1 <- print(Table, quote=FALSE, smd=F, nonnormal=convar,minMax=TRUE)
# write.csv(tab1,here::here("output", "wp2_2", "checks", paste0("check_WP2_2, COVID_",COVID,"_",Sys.Date(),".csv")))          

# Using TableOne
# for (nm in names(datasets)) {
#   
#   dat <- datasets[[nm]]
# # includeNA=TRUE includes NA as a regular factor level and not missing
#   
#   Table <- CreateTableOne(vars=Vars, strata="diag", factorVars = FactorVars, data=dat,
#                           test=FALSE, smd=F)
#   tab1 <- print(Table, quote=FALSE, smd=F, nonnormal=convar,cramVars="sex")
#   
#   write.csv(tab1,here::here("output", "wp2_2", "Btables", paste0(nm,"_baseline table WP2_2, COVID_",COVID,"_",Sys.Date(),".csv"))            )
#   
# }

