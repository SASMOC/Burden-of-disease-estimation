#PACKAGES USED
library(tidyr)
library(tidyverse)
library(janitor)
library(dplyr)
library(ggplot2)
library(readr)
library(readxl)
library(stringr)
AKI_CKD_BOD <- read_xlsx(file.path(Sys.getenv("USERPROFILE"), "Downloads/AKI_CKD_Burden_of_Disease_20260629 (2).xlsx"),sheet = "CKD_National")
CKD_COUNTY_LEVEL <- read_csv(file.path(Sys.getenv("USERPROFILE"), "Downloads/ckd_country_level_data.xlsx - Sheet1.csv"))

#Checking for the dimensions of the two data sets
dim(AKI_CKD_BOD)
colnames(AKI_CKD_BOD)
dim(AKI_CKD_BOD)
colnames(CKD_COUNTY_LEVEL)

#checking for missing values
colSums(is.na(AKI_CKD_BOD))
sum(is.na(AKI_CKD_BOD))
AKI_CKD_BOD[is.na(AKI_CKD_BOD$gender),c("Year","gender")]
AKI_CKD_BOD[is.na(AKI_CKD_BOD$`Age years categorical`),c("Year","gender")]

#CHECKING FOR DUPLICATED ENTRIES
sum(duplicated(AKI_CKD_BOD))
sum(duplicated(CKD_COUNTY_LEVEL))

#cleaning the names/column names
AKI_CKD_BOD_CLEAN <- AKI_CKD_BOD %>%
  clean_names()
CKD_COUNTY_LEVEL_CLEAN <- CKD_COUNTY_LEVEL %>%
  clean_names()


#CHECKING FOR ANY POSSIBLE MISSING ENTRIES IN FACTOR LEVELS
levels(as.factor(AKI_CKD_BOD_CLEAN$gender))
sum(is.na(AKI_CKD_BOD_CLEAN$gender))
sum(is.na(AKI_CKD_BOD_CLEAN$ckd_stage))


#comparing the total number of entries between AKI_CKD_BOD and CKD_COUNTY_SUMMARY
AKI_CKD_BOD_CLEAN %>%
  summarise(Total_Deaths = sum(deaths_unadjusted , na.rm = TRUE),
            Total_Cases = sum(cases_unadjusted , na.rm = TRUE),
            Total_population = sum(population_total , na.rm = TRUE),
            DALYS = sum(dalys_unadjusted)
  )

CKD_COUNTY_LEVEL_CLEAN <- CKD_COUNTY_LEVEL_CLEAN %>%
  mutate(
    both_number = str_extract(both_number, "^[0-9,.]+"),
    both_number = as.numeric(gsub(",", "", both_number))
  )
table(CKD_COUNTY_LEVEL_CLEAN$measure_name)
CKD_COUNTY_LEVEL_CLEAN %>%
  summarise(
    Total_Deaths = sum(both_number[measure_name == "Deaths"], na.rm = TRUE),
    Total_Cases = sum(both_number[measure_name == "Prevalence"], na.rm = TRUE),
    Total_DALYs = sum(both_number[measure_name == "DALYs (Disability-Adjusted Life Years)"], na.rm = TRUE)
  )

#checking for outliers
boxplot(
  AKI_CKD_BOD_CLEAN$dalys_unadjusted,
  AKI_CKD_BOD_CLEAN$cases_unadjusted,
  AKI_CKD_BOD_CLEAN$population_total,
  AKI_CKD_BOD_CLEAN$deaths_unadjusted)

boxplot(CKD_COUNTY_LEVEL_CLEAN$both_number,
        main = "Boxplot of CKD Counts",
        ylab = "Both Number",
        col = "lightblue")


#THE TWO DATA SETS HAVE NO OUTLIERS



