# Baseline_WP2_1.R
# Script to analyse data for WP2_1 of the REDUCE HF project
# KSTaylor


rm(list=ls()) 

today=Sys.Date()
today

#install.packages("tableone")


# Load packages
library(lubridate)
library(dplyr)
library(tidyr)
library(arrow)
library(gtsummary)
library(fs)
library(purrr)
library(readr)
library(here)

dir_create(here::here("output", "wp2_1"), recurse = TRUE)
dir_create(here::here("output", "wp2_1", "checks"), recurse = TRUE)
dir_create(here::here("output", "wp2_1", "tables"), recurse = TRUE)



# COVID
df <- read_feather(here::here("output", "file4analysisWP2_1_COVID.feather"))
#df <- read_feather(here::here("analysis", "dummy data", "dummyWP1.feather"))

COVID <- 1
# Post_COVID
#df <- read_feather(here::here("output", "file4analysisWP2_1_postCOVID.feather"))
#COVID <- 0


table(df$ethnicity_cat)


Vars <- c("age", "sex",  "ethnicity_cat", "smoking","ihd", "copd","sbp","dbp",
          "cholesterol", "hypertension", "ckd", "obesity", "diabetes", "deprived", 
          "homeless", "carehome", "LD", "housebound", "NP2symp","near_echo", "near_echoref",
          "substance_abuse", "smi", "non_english_sp", "NP2symp_cat", "near_np")
convar <- c("age", "sbp", "dbp","cholesterol", "NP2symp")
FactorVars <-  c("sex", "ethnicity_cat","smoking", "ihd", "copd", 
                 "hypertension", "ckd", "obesity", "deprived",
                 "homeless", "carehome", "LD", "housebound", 
                 "substance_abuse", "smi", "non_english_sp",
                 "NP2symp_cat","near_echo", "near_echoref","near_np"
                 )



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
        mutate(sex = "Overall")
    
    by_sex <- data %>%
      group_by(sex) %>%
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
      mutate(sex = as.character(sex))
    
    bind_rows(overall, by_sex) %>%
      select(-qs) %>%
      mutate(
        population = population,
        variable = v
      ) %>%
      select(population, variable, sex, everything())
    
  }))
}
# Categorical
summarise_categorical <- function(data, population) {
  
  bind_rows(lapply(FactorVars, function(v) {
    
    overall <- data %>%
      transmute(level = as.character(.data[[v]])) %>%
      count(level, name = "n") %>%
      mutate(sex = "Overall")
    
    by_sex <- data %>%
      transmute(
        sex = as.character(sex),
        level = as.character(.data[[v]])
      ) %>%
      count(sex, level, name = "n")
    
    bind_rows(overall, by_sex) %>%
      complete(sex,level, fill = list(n = 0)) %>%
      group_by(sex) %>%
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
      select(population, variable, sex, everything())
    
  }))
}

# Subgroups 

subgroups <- list(
  "All patients" = quote(symp==1),
  "With diabetes" = quote(symp==1 & diabetes == 1),
  "No diabetes" = quote(symp==1 & diabetes == 0),
  "Hypertensive" = quote(symp==1 & hypertension == 1),
  "Not hypertensive" = quote(symp==1 & hypertension == 0),
  "Deprived" = quote(symp==1 & deprived=="Bottom quintile"),
  "Not deprived" = quote(symp==1 & deprived=="Not deprived"),
  "With obesity" = quote(symp==1 & obesity==1),
  "No obesity" = quote(symp==1 & obesity==0)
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
    tibble(sex = "Overall", n = nrow(dat)),
    dat %>%
      count(sex) %>%
      mutate(sex = as.character(sex))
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
  filter(variable != "sex")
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

# Check sample sizes by population and sex
print(sample_sizes_all, n = Inf)

# Check continuous statistics
head(continuous_all)

# Check categorical statistics
head(categorical_all)



write.csv(continuous_all,here::here("output", "wp2_1", "tables", paste0("continuous_summary, COVID_",COVID,"_",Sys.Date(),".csv")), row.names=FALSE)
write.csv(categorical_all,here::here("output", "wp2_1", "tables", paste0("categorical_summary, COVID_",COVID,"_",Sys.Date(),".csv")), row.names=FALSE)
write.csv(sample_sizes_all,here::here("output", "wp2_1", "tables", paste0("sample_sizes, COVID_",COVID,"_",Sys.Date(),".csv")), row.names=FALSE)

# to compare simple code with TableOne
#install.packages("tableone")
# library(tableone)
# 
# df1 <- subset(df, symp==1)
# nrow(df1)
# 
# Table <- CreateTableOne(vars=Vars, strata="sex", factorVars = FactorVars, data=df1,
#                            test=FALSE, smd=F)
# tab1 <- print(Table, quote=FALSE, smd=F, nonnormal=convar,cramVars="sex")
# write.csv(tab1,here::here("output", "wp2_1", "tables", paste0("check_WP2_1, COVID_",COVID,"_",Sys.Date(),".csv")))



# # Check distributions of continuous variables - using gtsummary too slow
#
# df1 <- subset(df, symp==1)
# nrow(df1)
#
#
#
# Table <- tbl_summary(
#   df1, include=c(age, ethnicity_cat, smoking,ihd,copd,sbp,dbp,
#                  cholesterol, hypertension, ckd,obesity, diabetes, deprived,
#                  homeless, carehome, LD, housebound, NP2symp,near_echo, near_echoref,
#                  substance_abuse, smi, non_english_sp, NP2symp_cat, near_np),
#   by= sex,
#   missing="no"
# )
#
# tab_df<-as_tibble(Table)
# write.csv(tab_df,here::here("output", "wp2_1", "checks", paste0("check_WP2_1, COVID_",COVID,"_",Sys.Date(),".csv")))
#
# # Alternative but too slow and CSV not available
#
# Table %>%
#   as_gt() %>%
#   gt::gtsave(here::here("output", "wp2_1", "tables", paste0("check_WP2_1, COVID_",COVID,"_",Sys.Date(),".docx")))
#
#
#
# for (nm in names(datasets)) {
#
#   dat <- datasets[[nm]]
#   Table <- tbl_summary(
#     dat, include=c(age, ethnicity_cat, smoking,ihd,copd,sbp,dbp,
#                    cholesterol, hypertension, ckd,obesity, diabetes, deprived,
#                    homeless, carehome, LD, housebound, NP2symp,near_echo, near_echoref,
#                    substance_abuse, smi, non_english_sp, NP2symp_cat, near_np),
#     by= sex,
#     missing="no"
#        )
#
#   tab_df<-as_tibble(Table)
#   write.csv(tab_df,here::here("output", "wp2_1", "checks", paste0(nm,"check_WP2_1, COVID_",COVID,"_",Sys.Date(),".csv")))
#
#
#  # too slow
#   # Table %>%
#   #   as_gt() %>%
#   #   gt::gtsave(here::here("output", "wp2_1", "checks", paste0(nm, "check_WP2_1, COVID_",COVID,"_",Sys.Date(),".docx")))
# }




# # Using TableOne not available in OS
# 
# # QUERY To add MLTCs
# df1 <- subset(df, symp==1) 
# df2 <- subset(df, symp==1 & copd==1)
# df3 <- subset(df, symp==1 & copd==0)
# df4 <- subset(df, symp==1 & hypertension==1)
# df5 <- subset(df, symp==1 & hypertension==0)
# df6 <- subset(df, symp==1 & diabetes==1)
# df7 <- subset(df, symp==1 & diabetes==0)
# df8 <- subset(df, symp==1 & deprived=="Bottom quintile")
# df9 <- subset(df, symp==1 & deprived=="Not deprived")
# df10 <- subset(df, symp==1 & obesity==1)
# df11 <- subset(df, symp==1 & obesity==0)
# 
# datasets <- list(df1=df1, df2=df2,
#                  df3=df3, df4=df4,
#                  df5=df5, df6=df6,
#                  df7=df7, df8=df8,
#                  df9=df9, df10=df10,
#                  df11=df11
# )

# Check distributions of continuous variables -

# df1 <- subset(df, symp==1)
# nrow(df1)

# Table <- CreateTableOne(vars=convar, strata="sex", data=df1)
# tab1 <- print(Table, quote=FALSE, smd=F, nonnormal=convar,minMax=TRUE)
# write.csv(tab1,here::here("output", "wp2_1", "checks", paste0("check_WP2_1, COVID_",COVID,"_",Sys.Date(),".csv")))

# for (nm in names(datasets)) {
#
#   dat <- datasets[[nm]]
# # includeNA=TRUE includes NA as a regular factor level and not missing
#   Table <- CreateTableOne(vars=Vars, strata="sex", factorVars = FactorVars, data=dat,
#                           test=FALSE, smd=F)
#   tab1 <- print(Table, quote=FALSE, smd=F, nonnormal=convar,cramVars="sex")
#
#   write.csv(tab1,here::here("output", "wp2_1", "tables", paste0(nm,"_baseline table WP2_1, COVID_",COVID,"_",Sys.Date(),".csv"))            )
#
# }



  
