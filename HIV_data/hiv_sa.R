#Loading Libraries
pacman :: p_load(
  dplyr,
  tidyr,
  janitor,
  tidyverse,
  readxl,
  data.table,
  DataExplorer,
  arsenal, 
  naniar,
  gtsummary,
  gt, 
  stringr,
  sf
)







setwd("~/Documents/HIV_data")


#Loading the shapefile
shapefile <- st_as_sf (st_read("shapefiles/gadm41_KEN_1.shp"))




shapefile <- shapefile |>
  mutate(
    county = case_when(
      NAME_1 == "Elgeyo-Marakwet" ~ "Elgeyo Marakwet",
      #NAME_1 == "Tharaka-Nithi"   ~ "Tharaka Nithi",
      #NAME_1 == "Murang'a"   ~ "Muranga",
      TRUE ~ NAME_1
    )
  )




#Loading datasets
CT_patient<- fread("CT_Patient.csv")
CT_adverse<- fread("CT_AdverseEvents.csv")
CT_allergies<- fread("CT_AllergiesChronicIllness.csv")
CT_ART<- fread("CT_ARTPatients.csv")
CT_depression<- fread("CT_DepressionScreening.csv")
CT_drug<- fread("CT_DrugAlcoholScreening.csv")
CT_counselling<- fread("CT_EnhancedAdherenceCounselling.csv")
CT_patientbaseline<- fread("CT_PatientBaselines.csv")
CT_patientpharmacy<- fread("CT_PatientPharmacy.csv")
CT_patientstatus<- fread("CT_PatientStatus.csv")
CT_patientvisits<- fread("CT_PatientVisits.csv")
CT_violence<- fread("CT_ViolenceScreening.csv")




#Cleaning CT_allergies
CT_allergies_clean <- CT_allergies %>%
  mutate(
    illness_list = str_split(ChronicIllness, "\\|"),
    onset_list = str_split(ChronicOnsetDate, "\\|"),
    control_list = str_split(Controlled, "\\|")
  ) %>%
  rowwise() %>%
  mutate(
    max_len = max(
      length(illness_list),
      length(onset_list),
      length(control_list)
    ),
    illness_list = list(c(illness_list, rep(NA, max_len - length(illness_list)))),
    onset_list  = list(c(onset_list,  rep(NA, max_len - length(onset_list)))),
    control_list = list(c(control_list, rep(NA, max_len - length(control_list))))
  ) %>%
  ungroup() %>%
  unnest(c(illness_list, onset_list, control_list)) %>%
  rename(
    chronic_illness = illness_list,
    chronic_onset_date = onset_list,
    controlled  = control_list ) |>
  select(V1,UniqueID, SiteCode, VisitDate,chronic_illness, chronic_onset_date, controlled ) |>
  mutate(
    chronic_illness_clean = str_to_title(
      case_when(
        chronic_illness %in% c("NULL", "None", "") ~ NA_character_,
        str_detect(tolower(chronic_illness), "hyperte") ~ "hypertension",
        str_detect(tolower(chronic_illness), "diabetes") ~ "diabetes",
        str_detect(tolower(chronic_illness), "asthma") ~ "asthma",
        str_detect(tolower(chronic_illness), "epilepsy") ~ "epilepsy",
        str_detect(tolower(chronic_illness), "mental") ~ "mental illness",
        str_detect(tolower(chronic_illness), "obesity") ~ "obesity",
        str_detect(tolower(chronic_illness), "hyperlip|dyslip") ~ "hyperlipidaemia",
        str_detect(tolower(chronic_illness), "arthritis") ~ "arthritis",
        str_detect(tolower(chronic_illness), "cardio|heart") ~ "cardiovascular disease",
        str_detect(tolower(chronic_illness), "kidney|renal") ~ "chronic kidney disease",
        str_detect(tolower(chronic_illness), "thyroid") ~ "thyroid disease",
        str_detect(tolower(chronic_illness), "cancer") ~ "cancer",
        str_detect(tolower(chronic_illness), "alzheimer|dementia") ~ "dementia",
        str_detect(tolower(chronic_illness), "copd|obstructive pulmonary") ~ "copd",
        str_detect(tolower(chronic_illness), "hepatic|hepatitis") ~ "chronic liver disease",
        str_detect(tolower(chronic_illness), "deaf|hearing") ~ "hearing impairment",
        str_detect(tolower(chronic_illness), "sickle") ~ "sickle cell anaemia",
        str_detect(tolower(chronic_illness), "osteoporosis") ~ "osteoporosis",
        str_detect(tolower(chronic_illness), "multiple sclerosis") ~ "multiple sclerosis",
        str_detect(tolower(chronic_illness), "other") ~ "other chronic illness",
        TRUE ~ chronic_illness
      )
    )
  )




# Cleaning CT_patient -----------------------------------------------------
CT_patient_clean <- CT_patient |>
  mutate(EducationLevel = case_when(
    EducationLevel == " None" ~ NA_character_,
    EducationLevel == "FORM 1 TO 2" ~ "SECONDARY SCHOOL",
    EducationLevel == "PRIMARY" ~ "PRIMARY SCHOOL",
    EducationLevel == "SecondarySchool" ~ "SECONDARY SCHOOL",
    EducationLevel == "STANDARD 1 TO 3" ~ "PRIMARY SCHOOL",
    EducationLevel == "STANDARD 4 TO 8" ~ "PRIMARY SCHOOL",
    EducationLevel == "SECONDARY" ~ "SECONDARY SCHOOL",
    EducationLevel == "PRIMARY SCHOOL EDUCATION INCOMPLETE" ~ "PRIMARY SCHOOL",
    EducationLevel == "FORM 3 TO 4" ~ "SECONDARY SCHOOL",
    EducationLevel == "null" ~ NA_character_,
    EducationLevel == "OTHER NON-CODED" ~ "OTHER",
    EducationLevel == "college-university-polytechnic" ~ "HIGHER EDUCATION",
    EducationLevel == "COLLEGE" ~ "HIGHER EDUCATION",
    EducationLevel == "Not Schooling" ~ "NONE",
    EducationLevel == "PRESCHOOL EDUCATION LEVEL" ~ "PRESCHOOL",
    EducationLevel == "PRE PRIMARY" ~ "PRESCHOOL",
    EducationLevel == "JUNIOR HIGH SCHOOL EDUCATION" ~ "SECONDARY SCHOOL",
    EducationLevel == "SENIOR HIGH SCHOOL EDUCATION" ~ "SECONDARY SCHOOL",
    EducationLevel == "NO FORMAL EDUCATION" ~ "NONE",
    EducationLevel == "ADULT EDUCATION" ~ "HIGHER EDUCATION",
    TRUE ~ EducationLevel
  ),
  Sex = case_when(
    Sex == "Female" ~ "F",
    Sex == "Male" ~ "M",
    TRUE ~ Sex
  )) 








# Cleaning latest CT_patientstatus ------------------------------------------------
last_patientstatus <- CT_patientstatus |>
  mutate(ExitReason = case_when(
    ExitReason == "OTHERS" ~ "OTHER",
    is.na(ExitReason) ~ "UNKNOWN",
    TRUE ~ ExitReason
  )) |>
  arrange(UniqueID, desc(ExitDate)) |>
  group_by(UniqueID) |>
  slice(1) |>
  ungroup() 


#Last patient visits


last_patientvisits <- CT_patientvisits |>
  arrange(UniqueID, desc(VisitDate)) |>
  group_by(UniqueID) |>
  slice(1) |>
  ungroup() |>
  rename(VisitDateVisits = VisitDate)












#### cleaning CT_drug 
alcohol_screening <- CT_drug |>
  mutate(drinking_alcohol = case_when(
    DrinkingAlcohol %in% c("Monthly or less", "2 to 3 times a week", "4 or More Times a Week", 
                           "2 to 4 times a month") ~ "Yes",
    DrinkingAlcohol %in% c("Never") ~ "No",
    TRUE ~ NA_character_ ),
    smoking = case_when(
      Smoking %in% c("Current light tobacco smoker", "Current heavy tobacco smoker", 
                     "Current some day smoker", "Former cigarette smoker") ~ "Yes",
      Smoking %in% c("Never smoked") ~ "No",
      TRUE ~ NA_character_ ),
    drug_use = case_when(
      DrugUse %in% c("4 or More Times a Week", "2 to 3 times a week", 
                     "Monthly or less", "2 to 4 times a month", "Yes") ~ "Yes",
      DrugUse %in% c("Never", "No") ~ "No",
      TRUE ~ NA_character_
    )) |> 
  select(UniqueID, drinking_alcohol, smoking, drug_use) |>
  clean_names() 




alcohol_screening <-alcohol_screening |>
  group_by(unique_id) |>
  summarise(
    drinking_alcohol = if_else(
      any(drinking_alcohol == "Yes", na.rm = TRUE),
      "Yes",
      "No"
    ),
    smoking = if_else(
      any(smoking == "Yes", na.rm = TRUE),
      "Yes",
      "No"
    ),
    drug_use = if_else(
      any(drug_use == "Yes", na.rm = TRUE),
      "Yes",
      "No"
    ),
    .groups = "drop"
  )



######### Patients Missed Visits #######
next_visits <- CT_patientvisits |>
  dplyr :: select(UniqueID, VisitDate, NextAppointmentDate) |>
  arrange(UniqueID, VisitDate) |>
  group_by(UniqueID) |>
  mutate(
    next_visit_date = lead(VisitDate)) |>
  ungroup()




missed_visits <- next_visits |>
  mutate(
    missed_visit = case_when(
      next_visit_date <= NextAppointmentDate + 5 ~ "No",           
      NextAppointmentDate != next_visit_date ~ "Yes",                 
      TRUE ~ NA_character_)) |>
  group_by(UniqueID) |>
  summarise(
    missed_visits = sum(missed_visit == "Yes", na.rm = TRUE),
    total_scheduled = sum(!is.na(NextAppointmentDate)),
    .groups = "drop"
  )




#######merging datasets######




left_merged_data<- CT_patient_clean |>
  clean_names() |>
  dplyr::select(-v1) |>
  left_join(CT_ART|>dplyr::select(-V1) |>clean_names(), by=c("unique_id", "site_code")) |>
  left_join(CT_patientbaseline|>dplyr::select(-V1) |> clean_names(), by=c("unique_id", "site_code")) |>
  full_join(last_patientstatus|>dplyr::select(-V1) |> clean_names(), by = c("unique_id", "site_code")) |>
  left_join(alcohol_screening, by = "unique_id") |>
  left_join(missed_visits |> clean_names(), by = "unique_id") |>
  left_join(last_patientvisits |> clean_names(), by = "unique_id")
















left_merged_data<- left_merged_data |>
  clean_names() |>
  select(-status_at_ccc, -status_at_pmtct, -status_at_tb_clinic, -key_population_type, -population_type, -previous_art_use,
         -b_cd4date, -orphan, -sex_y) 




merged_data <- left_merged_data |>
  
  mutate(
    date_confirmed_hiv_positive = as.Date(date_confirmed_hiv_positive),
    dob = as.Date(dob),
    date_confirmed_clean = case_when(
      date_confirmed_hiv_positive == "7200-07-22" ~ as.Date("2007-07-22"),
      date_confirmed_hiv_positive == "5200-10-02" ~ as.Date("2005-10-02"),
      date_confirmed_hiv_positive == "4201-04-24" ~ as.Date("2010-04-24"),
      date_confirmed_hiv_positive == "3201-10-03" ~ as.Date("2014-10-03"),
      date_confirmed_hiv_positive == "3200-10-01" ~ as.Date("2007-10-01"),
      date_confirmed_hiv_positive == "3016-03-17" ~ as.Date("2016-03-17"),
      date_confirmed_hiv_positive == "3013-11-18" ~ as.Date("2013-11-18"),
      date_confirmed_hiv_positive == "3013-10-31" ~ as.Date("2013-10-31"),
      date_confirmed_hiv_positive == "3011-10-13" ~ as.Date("2011-10-13"),
      date_confirmed_hiv_positive == "3010-03-15" ~ as.Date("2010-03-15"),
      date_confirmed_hiv_positive == "3008-03-12" ~ as.Date("2008-03-12"),
      date_confirmed_hiv_positive == "3005-02-15" ~ as.Date("2005-02-15"),
      date_confirmed_hiv_positive == "2919-05-15" ~ as.Date("2009-05-15"),
      date_confirmed_hiv_positive == "2913-09-07" ~ as.Date("2013-09-07"),
      date_confirmed_hiv_positive == "2501-07-21" ~ as.Date("2015-07-21"),
      date_confirmed_hiv_positive == "2301-05-21" ~ as.Date("2013-05-21"),
      date_confirmed_hiv_positive == "2207-01-20" ~ as.Date("2007-01-20"),
      date_confirmed_hiv_positive == "2201-05-12" ~ as.Date("2001-05-12"),
      date_confirmed_hiv_positive == "2201-02-27" ~ as.Date("2014-02-27"),
      date_confirmed_hiv_positive == "2201-02-21" ~ as.Date("2011-02-21"),
      date_confirmed_hiv_positive == "2201-01-04" ~ as.Date("2011-01-04"),
      date_confirmed_hiv_positive == "2200-12-01" ~ as.Date("2004-12-01"),
      date_confirmed_hiv_positive == "2200-01-15" ~ as.Date("2007-01-15"),
      date_confirmed_hiv_positive == "2108-05-30" ~ as.Date("2008-05-30"),
      date_confirmed_hiv_positive == "2105-12-15" ~ as.Date("2015-12-15"),
      date_confirmed_hiv_positive == "2101-05-21" ~ as.Date("2011-05-21"),
      date_confirmed_hiv_positive == "2099-09-10" ~ as.Date("2009-09-10"),
      date_confirmed_hiv_positive == "2099-06-03" ~ as.Date("2009-06-03"),
      date_confirmed_hiv_positive == "2088-04-04" ~ as.Date("2008-04-04"),
      date_confirmed_hiv_positive == "2083-12-12" ~ as.Date("2013-12-12"),
      date_confirmed_hiv_positive == "2060-11-07" ~ as.Date("2006-11-07"),
      date_confirmed_hiv_positive == "2055-03-15" ~ as.Date("2005-03-15"),
      date_confirmed_hiv_positive == "2048-04-23" ~ as.Date("2008-04-23"),
      date_confirmed_hiv_positive == "2045-02-13" ~ as.Date("2015-02-12"),
      date_confirmed_hiv_positive == "2041-08-17" ~ as.Date("2017-08-17"),
      date_confirmed_hiv_positive == "2035-11-23" ~ as.Date("2015-11-23"),
      date_confirmed_hiv_positive == "2035-08-30" ~ as.Date("2005-08-30"),
      dob == date_confirmed_hiv_positive & age_enrollment != 999 ~ as.Date(dob + age_enrollment * 365.25),
      TRUE ~ date_confirmed_hiv_positive
    ),
    dob_clean = case_when(
      date_confirmed_hiv_positive < dob & !is.na(age_enrollment) & age_enrollment != 999 ~ as.Date(date_confirmed_hiv_positive - age_enrollment * 365.25),
      date_confirmed_hiv_positive < dob & !is.na(age_enrollment) & age_enrollment == 999 ~ NA_Date_,
      date_confirmed_hiv_positive <dob & is.na(age_enrollment) ~ NA_Date_, 
      TRUE ~ dob
    ),
    age_at_confirmation = as.integer(case_when(
      !is.na(dob_clean) & !is.na(date_confirmed_clean) ~ 
        lubridate :: time_length(interval(dob_clean, date_confirmed_clean), "years"),
      is.na(date_confirmed_clean) & is.na(dob_clean) & !is.na(age_enrollment) & age_enrollment != 999 ~
        age_enrollment,
      dob_clean > date_confirmed_clean ~ NA_real_,
      TRUE ~ NA_real_
    )),
    yob = lubridate::year(dob),
    mob = lubridate:: month(dob),
    date_confirmed_clean = case_when(
      date_confirmed_clean %in% c("2068-12-20", "2057-12-13", "2056-02-19", "2055-02-05", "2051-06-16", "2051-06-14",
                                  "2051-01-29", "2051-01-18", "2047-05-15", "2046-09-10", "2046-07-30", "2045-12-06",
                                  "2041-01-11", "2039-07-31", "2038-09-23", "2038-06-01", "2038-02-12", "2035-05-30",
                                  "2032-03-13", "2028-11-12" ) ~ date_confirmed_hiv_positive,
      TRUE ~ date_confirmed_clean
    ),
    dob_clean = case_when(
      date_confirmed_clean %in% c("2068-12-20", "2057-12-13", "2056-02-19", "2055-02-05", "2051-06-16", "2051-06-14",
                                  "2051-01-29", "2051-01-18", "2047-05-15", "2046-09-10", "2046-07-30", "2045-12-06",
                                  "2041-01-11", "2039-07-31", "2038-09-23", "2038-06-01", "2038-02-12", "2035-05-30",
                                  "2032-03-13", "2028-11-12" ) ~ as.Date(date_confirmed_clean - age_enrollment * 365.25),
      TRUE ~ dob_clean
      
    ))|>
  rename(last_visit_date = visit_date_visits ) |>
  dplyr ::select(unique_id, dob, dob_clean, date_confirmed_hiv_positive, date_confirmed_clean, age_enrollment, age_at_confirmation, age_art_start, age_last_visit, `sex_x`, marital_status,education_level,facility_name, county,sub_county,occupation, start_regimen,last_regimen,e_cd4, e_cd4date,last_cd4,last_cd4date,m12cd4, m12cd4date,
                 last_visit_date, exit_date, exit_reason,drinking_alcohol, smoking, drug_use, agency_name, partner_name)
















merged_data_clean <- 
  merged_data |>
  mutate(
    exit_reason = case_when(
      exit_reason == "OTHER" ~ "Others",
      exit_reason == "COMPLETED TREATMENT" ~ "Completed Treatment",
      exit_reason == "DEATH" ~ "Death",
      exit_reason == "ENDPMTCT" ~ "EndPMTCT",
      exit_reason == "OTHERS" ~ "Others",
      exit_reason == "STOPPED TREATMENT" ~ "Stopped Treatment",
      exit_reason == "TRANSFER OUT" ~ "Transfer Out",
      exit_reason == "UNKNOWN" ~ "Unknown",
      is.na(exit_date) & is.na(exit_reason) ~"Active",
      TRUE ~ exit_reason
    ),
    education_level = case_when(
      education_level %in% c("NA", "null", "OTHER NON-CODED", "OTHER") ~ NA_character_,
      education_level %in% c("NONE", "NO FORMAL EDUCATION", "Not Schooling", " None") ~ "No formal education",
      education_level %in% c("PRIMARY", "PRIMARY SCHOOL", "STANDARD 4 TO 8", "PRE PRIMARY", "PRIMARY SCHOOL EDUCATION INCOMPLETE",
                             "STANDARD 1 TO 3", "PRESCHOOL EDUCATION LEVEL", "PRESCHOOL") ~ "Primary",
      education_level %in% c("FORM 3 TO 4", "SECONDARY SCHOOL", "JUNIOR HIGH SCHOOL EDUCATION", "SECONDARY", "SecondarySchool", "FORM 1 TO 2",
                             "SENIOR HIGH SCHOOL EDUCATION") ~ "Secondary",
      education_level %in% c("COLLEGE", "ADULT EDUCATION", "HIGHER EDUCATION", "college-university-polytechnic" ) ~ "Tertiary" ,
      education_level == "SPECIAL EDUCATION RECEIVED" ~ NA_character_,
      TRUE ~ education_level
    ),
    marital_status = case_when(
      marital_status %in% c("COHABITING") ~  "Married/Cohabiting",
      marital_status %in% c("DIVORCED", "SEPARATED") ~  "Widowed/Divorced/Sep",
      marital_status %in% c("MARRIED MONOGAMOUS", "YES", "MARRIED POLYGAMOUS") ~  "Married/Cohabiting",
      marital_status %in% c("MINOR", "NO") ~ "Single",
      marital_status %in% c("Unknown", "UNKNOWN") ~ NA_character_ ,
      marital_status %in% c("WIDOWED") ~ "Widowed/Divorced/Sep",
      TRUE ~ marital_status
    ),
    exit_date = case_when(
      last_visit_date > exit_date & exit_reason %in% c("LTFU", "Transfer Out") ~ as.Date(last_visit_date),
      TRUE ~ as.Date(exit_date)
    ),
    outcome = case_when(
      exit_reason == "Death" ~ "Death",
      TRUE ~ "Censored"
    ),
    sex = if_else(`sex_x`== "F", "Female", "Male"),
    age_at_confirmation = as.integer(age_at_confirmation),
    age_group = case_when(
      age_at_confirmation > 0 & age_at_confirmation <=4 ~ "0-4",
      age_at_confirmation > 4 & age_at_confirmation <=9 ~ "5-9",
      age_at_confirmation > 9 & age_at_confirmation <=14 ~ "10-14",
      age_at_confirmation > 14 & age_at_confirmation <=19 ~ "15-19",
      age_at_confirmation >19 & age_at_confirmation <=35 ~ "20-35",
      age_at_confirmation >35 & age_at_confirmation < 50 ~ "36–49",
      age_at_confirmation >= 50 ~ "50 and Above",
      TRUE ~ NA_character_
    ),
    baseline_cd4 = case_when(
      e_cd4 <= 100 ~ "<=100",
      e_cd4 >100 & e_cd4 < 200 ~ "101-199",
      e_cd4 >= 200 & e_cd4 < 350 ~ "200-349",
      e_cd4 >= 350 ~ "350+",
      TRUE ~ NA_character_
    ),
    employed = case_when(
      occupation %in% c( "OTHER NON-CODED","Farmer", "Employee", "Housework", 
                         "Trader", "Casual labor", "Small business owner", 
                         "Driver", "Professional", 
                         "Vegetable seller", "Fisherman", "Non-provider-initiated HIV testing and counseling", 
                         "motor boat sports", "Fisher's Syndrome", 
                         "Self employed", "Clinical officer/physician assistant", 
                         "Working in the agriculture, hunting or fishing industry", 
                         "NURSE","EMPLOYED OUTSIDE HOME") ~ "Employed",
      occupation %in% c("None", "Retired", "Unemployed") ~ "Not Employed",
      occupation %in% c( "Student", "Pre-school-aged child", "School age but not in school", 
                         "Primary school education incomplete", 
                         "Junior high school education", 
                         "Senior high school education", 
                         "Special education received") ~ "Student",
      TRUE ~ NA_character_
    ),
    age_art_start = case_when(
      age_art_start == 999 ~ NA_real_,
      TRUE ~ age_art_start
    ),
    changed_regimen = case_when(
      start_regimen == last_regimen ~ 0,
      start_regimen != last_regimen ~ 1,
      is.na(start_regimen) ~ NA_real_,
      is.na(last_regimen) ~ NA_real_,
      TRUE ~ NA_real_
    ))








regimen_change <- CT_patientpharmacy |>
  clean_names() |>
  group_by(unique_id) |>
  summarise(
    unique_regimens = n_distinct(drug),
    n_switches = n_distinct(drug) - 1,  
    .groups = "drop"
  )




merged_data_clean <- merged_data_clean |>
  left_join(regimen_change, by ="unique_id") |>
  rename(regimen_switches = n_switches,
         no_of_regimens = unique_regimens)




hiv_comorbidities <- CT_allergies_clean |>
  clean_names() |>
  mutate(value = 1) |>
  group_by(unique_id, chronic_illness_clean) |>
  summarise(value = max(value), .groups = "drop") |>
  pivot_wider(
    names_from = chronic_illness_clean,
    values_from = value,
    values_fill = 0
  ) |>
  rowwise() %>%
  mutate(total_comorbidities = sum(c_across(-unique_id))) %>%
  ungroup()




merged_data_clean2 <- merged_data_clean |>
  left_join(hiv_comorbidities, by = "unique_id") |>
  select(-`NA`) |>
  mutate(changed_regimen = case_when(no_of_regimens >1 ~ 1, no_of_regimens == 1 ~ 0 ,TRUE ~ changed_regimen))




write.csv(merged_data_clean2, "hiv_data.csv", row.names = FALSE)  


merged_data_clean2 <- fread("hiv_data.csv")


##################################################################################
####################################################
hiv_data_clean <- 
  merged_data_clean2|>
  mutate(start_year = year(dob_clean)+age_art_start,
         exit_year = year(as.Date(exit_date)),
         exit_year = case_when(
           exit_reason == "Active" ~ 2025,
           TRUE ~ exit_year),
         #regimen
         no_of_regimens = if_else(no_of_regimens >= 6, "6+", as.character(no_of_regimens)),
         total_comorbidities = if_else(total_comorbidities >=3,"3+", as.character(total_comorbidities)),
         start_year = case_when(
           start_year < date_confirmed_clean ~ year(date_confirmed_clean),
           TRUE ~ start_year
         ),
         person_year = exit_year - start_year,
         comorbidity = as.factor(case_when(total_comorbidities %in% c("1","2", "3+") ~ "Yes", TRUE ~ "No")),
         years_before_art_init = start_year - year(date_confirmed_clean)
  ) |>
  filter(
    !is.na(dob_clean),
    !start_year < year(date_confirmed_clean),
    !person_year < 0
  ) |>
  dplyr:: select(-regimen_switches)




####incidence#####




avg_incidence <- incidence |>
  group_by(year) |>
  summarise(incidence = mean(incidence,na.rm = TRUE)) |>
  ggplot(aes(x= reorder(year,incidence),y=incidence)) +
  geom_col(fill = "tomato") +
  theme_minimal() +
  labs(x = "Year", y = "Incidence per 100,000")




ggsave("avg_incidence.png")  


###age distribution##
hiv_data_clean |>
  mutate(age =hiv_data_clean <- 
           merged_data_clean2|>
           mutate(start_year = year(dob_clean)+age_art_start,
                  exit_year = year(as.Date(exit_date)),
                  exit_year = case_when(
                    exit_reason == "Active" ~ 2025,
                    TRUE ~ exit_year),
                  #regimen
                  no_of_regimens = if_else(no_of_regimens >= 6, "6+", as.character(no_of_regimens)),
                  total_comorbidities = if_else(total_comorbidities >=3,"3+", as.character(total_comorbidities)),
                  start_year = case_when(
                    start_year < date_confirmed_clean ~ year(date_confirmed_clean),
                    TRUE ~ start_year
                  ),
                  person_year = exit_year - start_year,
                  education_level = case_when(
                    education_level == "Higher" ~ "Tertiary",
                    TRUE ~ education_level
                  ),
                  marital_status = case_when(
                    marital_status %in% c("Widowed","Divorced/Sep") ~ "Widowed/Divorced/Sep",
                    marital_status %in% c("Married", "Cohabiting") ~ "Married/Cohabiting",
                    marital_status == "OTHER" ~ NA_character_,
                    TRUE ~ marital_status
                  )
           ) |>
           filter(
             !is.na(dob_clean),
             !start_year < year(date_confirmed_clean),
             !person_year < 0
           ) |>
           select(-regimen_switches))












age_dist <- hiv_data_clean |>
  group_by(age_at_confirmation, sex) |>
  summarise(n=n())|>
  ggplot(aes(x=age_at_confirmation, y=n,fill=sex)) +
  geom_bar(stat ="identity") +
  theme_minimal() +
  labs(
    title = "Age Distribution of Persons with HIV",
    x ="Age when confirmed HIV Positive",
    y = "Persons Living with HIV"
  ) +
  theme(  plot.title = element_text(hjust = 0.5))




ggsave("age_dist.png")   












######regimens#######
hiv_data_clean |>
  group_by(start_regimen) |>
  summarise(n = n()) |>
  arrange(n) |>
  print(n=Inf)








start_reg <- hiv_data_clean |>
  filter(start_regimen %in% c(
    "3TC+EFV+TDF","3TC+DTG+TDF","3TC+AZT+NVP",
    "3TC+D4T+NVP","3TC+NVP+TDF"
  )) |>
  group_by(start_regimen, person_year) |>
  summarise(n = n(), .groups = "drop") |>
  ggplot(aes(x = person_year, y = n, fill = start_regimen)) +
  geom_bar(stat = "identity", position = "fill") +
  scale_y_continuous(labels = function(x) x * 100) +
  theme_minimal() +
  labs(
    x = "Time after ART initiation (Years)",
    y = "Percentage of PLHIV(%)",
    fill = "Starting Regimen"
  ) +
  scale_fill_brewer(palette = "Set1")




ggsave("start_reg.png", dpi = 300)  
















baseline_cd4 <- hiv_data_clean |>
  filter(!is.na(baseline_cd4)) |>
  group_by(baseline_cd4, outcome) |>
  summarise(n = n(), prop = n/nrow(hiv_data_clean|>filter(!is.na(baseline_cd4)))*100) |>
  ggplot(aes(x = reorder(baseline_cd4, baseline_cd4), y = prop, fill =factor(outcome, labels = c("Alive", "Died")))) +
  geom_col() +
  labs(title = "Distribution of Baseline CD4 counts",
       x = "Baseline CD4", y = "Persons Living with HIV", fill = "Outcome") +
  theme(
    plot.title = element_text(hjust = 0.5)
  )




ggsave("baseline_cd4.png")












alc_screening <- hiv_data_clean |>
  filter(!is.na(drinking_alcohol))|>
  group_by(person_year, drinking_alcohol) |>
  summarise(n = n()) |>
  ggplot(aes(x= person_year, y=n, fill = drinking_alcohol)) +
  geom_col()






pacman :: p_load(
  wordcloud,
  tm,
  RColorBrewer
)


words_separated <- CT_adverse |>
  mutate(words = as.character(AdverseEvent)) |>  
  separate_rows(words, sep = "\\|") |>   
  mutate(words = str_to_title(words)) |>       
  mutate(words = gsub("[[:punct:]]", "", words)) |>
  filter(words != "")  |>
  mutate(
    words = if_else(words %in% c("Lidodistrophy", "Lipodystrophy", "Lidodistrophyperipheral Neuropathy" ), "Lipodystrophy", words),
    words =  if_else(words == "Join Pain","Joint Pain", words ),
    words = if_else(words == "Skin Rush", "Skin Rash", words),
    words =  if_else(words == "Anemia", "Anaemia", words),
    words = if_else(words == "Nvp Rash", "Nevirapine Rash", words),
    words = if_else(words == "Cns", "CNS", words),
    words = if_else(words == "Gi Upset", "GI Upset", words),
    words = if_else(words == "Lactic Acidiosis", "Lactic Acidosis", words),
    words = if_else(words == "Bradycodia", "Bradycardia", words),
    words = if_else(words ==  "Neophropathy", "Nephropathy", words),
    words = if_else(words == "Immulogical Failure","Immunological Failure", words),
    words = if_else(words == "Creatinenes", "Creatinine", words),
    words = if_else(words == "History Of Mental Il" , "Mental Illness", words),
    words = if_else(words ==  "Ctx", "Co-trimoxazole", words),
    words = if_else(words == "Jaudice", "Jaundice", words),
    words = if_else(words == "Other Arv Drug Side Effect", "Other ARV Drug Side Effect", words),
    words = if_else(words == "Haart", "HAART", words),
    words = if_else(words == "Rash", "Skin Rash", words),
    words = if_else(words == "AnxietyDepression", "Anxiety", words),
    words = if_else(words == "Hepatic Toxicity", "Hepatotoxicity", words),
    words = if_else(words == "NauseaVomit", "Nausea", words)
  ) |>
  filter(!words %in% c("Unknown", "Iss", "Other Adrs", "Other"))


word_freq_df <- words_separated |>
  count(words, sort = TRUE)
png("adverse_wordcloud.png", width = 1600, height = 1200, res = 300)  # increase width/height/res for bigger image


# Draw the word cloud
wordcloud(
  words = word_freq_df$words,
  freq = word_freq_df$n,
  min.freq = 2,
  max.words = 100,
  random.order = FALSE,
  rot.per = 0.25,
  colors = brewer.pal(8, "Dark2"),
  scale = c(2.2, 0.9)
)


# Close the device to save the file
dev.off()



last_violencerecord <- CT_violence |>
  arrange(UniqueID, desc(VisitDate)) |>
  group_by(UniqueID) |>
  slice(1) |>
  ungroup() |>
  rename(VisitDateViolence = VisitDate)



cd4_counts <- CT_patientbaseline |>
  clean_names() |>
  arrange(unique_id, last_cd4date) |>
  group_by(unique_id) |>
  slice(1) |>
  left_join(hiv_data_clean |> dplyr::select(unique_id, start_year), by = "unique_id") |>
  mutate(year_last_cd4 = year(as.Date(last_cd4date))) |>
  mutate(cd4_count_since_art_init = year_last_cd4 - start_year) 



cd4_counts <- cd4_counts |>
  filter(!is.na(cd4_count_since_art_init), !is.na(last_cd4))

cd4_counts |>
  filter(last_cd4 <= 1500) |>
  filter(cd4_count_since_art_init >= 0) |>
  group_by(cd4_count_since_art_init) |>
  summarise(n = mean(last_cd4, na.rm=TRUE)) |>
ggplot(aes(x = cd4_count_since_art_init, y =n)) +
  geom_smooth(method = "gam", formula = y ~ s(x), se = TRUE) +
  theme_minimal()+
  scale_fill_viridis_c() +
  labs(
    x = "Years since ART initiation",
    y = "CD4 count",
    fill = "Number of patients"
  ) 

cd4_counts |>
  filter(last_cd4 <= 1500) |>
  filter(cd4_count_since_art_init >= 0) |>
  group_by(cd4_count_since_art_init) |>
  summarise(n = mean(last_cd4, na.rm = TRUE)) |>
  ggplot(aes(x = cd4_count_since_art_init, y = n)) +
  geom_smooth(method = "gam", formula = y ~ s(x), se = TRUE) +
  scale_y_continuous(limits = c(0, NA)) +
  theme_minimal() +
  labs(
    x = "Years since ART initiation",
    y = "Average last CD4 count"
  )


ggsave("last_cd4_count.png")

cd4_counts |>
  filter(last_cd4 <= 1500) |>
  filter(cd4_count_since_art_init > 0) |>
  ggplot( aes(x = cd4_count_since_art_init, y = last_cd4)) +
  geom_point()+
  scale_fill_viridis_c() +
  labs(
    x = "Years since ART initiation",
    y = "CD4 count",
    fill = "Number of patients"
  ) +
  theme_minimal()

cd4_counts |>
  filter(last_cd4 <= 1500) |>
  filter(cd4_count_since_art_init > 0) |>
  group_by(cd4)
  ggplot( aes(x = cd4_count_since_art_init, y = last_cd4)) +
  geom_smooth(method = "loess", se = TRUE) +
  scale_fill_viridis_c() +
  labs(
    x = "Years since ART initiation",
    y = "CD4 count",
    fill = "Number of patients"
  ) +
  theme_minimal()


cd4_counts |>
  group_by(unique_id) |>
  filter(!is.na(cd4_count_since_art_init), !is.na(last_cd4), last_cd4 <= 604) |>
  ggplot(aes(x = cd4_count_since_art_init, y = last_cd4)) +
  geom_jitter(width = 0.1, height = 0, alpha = 0.4) +
  # geom_smooth(method = "loess", linewidth = 1.2) +
  theme_minimal()

ggsave("cd4_counts.png")


ggplot(cd4_counts, aes(y = last_cd4)) +
  geom_boxplot(outlier.colour = "red", outlier.shape = 8) +
  theme_minimal() +
  labs(y = "Last CD4 count")















################################################################
############################################################################
###########Cox Proportional Hazard Model#######################




pacman :: p_load(
  survival,
  ranger,
  ggplot2,
  dplyr,
  ggfortify,
  survminer,
  gridExtra,
  broom,
  MASS,
  labelled
)




hiv_km <-
  hiv_data_clean |>
  mutate(start_regimen = case_when(start_regimen %in% c("3TC+EFV+TDF","3TC+DTG+TDF","3TC+AZT+NVP","3TC+D4T+NVP","3TC+NVP+TDF") ~ start_regimen,
                                   is.na(start_regimen) ~ NA_character_ , 
                                   TRUE ~ "Other"))|>
  mutate(
    event = as.numeric(if_else(outcome == "Death", "1", "0")),
    person_year = as.numeric(person_year),
    age_group = factor(age_group, 
                       levels = c("0-4", "5-9", "10-14", "15-19",
                                  "20-35", "36-50", "50 and Above")),
    changed_regimen = if_else(changed_regimen ==1, "Yes","No" ),
    Hypertension =  if_else(Hypertension ==1, "Yes","No" ) ,
    baseline_cd4 = e_cd4) |>
  left_join(missed_visits|>clean_names(), by = "unique_id") |>
  dplyr :: select(sex, employed,person_year, event, education_level, age_group, baseline_cd4, changed_regimen,marital_status, Hypertension, age_at_confirmation, drinking_alcohol, start_regimen, missed_visits, comorbidity, years_before_art_init) |>
  na.omit()




hiv_km$start_regimen <- relevel(factor(hiv_km$start_regimen), ref = "3TC+DTG+TDF")
library(Hmisc)


hiv_km <- hiv_km |>
  rename("Sex" = "sex",
         "Education Level" ="education_level",
         "Baseline cd4 count" = "baseline_cd4",
         "Changed Regimen" = "changed_regimen",
         "Marital Status" = "marital_status",
         "Age at Confirmation" = "age_at_confirmation",
         "Start Regimen" = "start_regimen") 




##multivariable model####
#with interaction
cox <- coxph(Surv(person_year, event) ~ Sex + employed + `Education Level` + age_group + `Baseline cd4 count` + `Changed Regimen` + `Marital Status` + Hypertension*`Start Regimen` + `Age at Confirmation` + drinking_alcohol + missed_visits + comorbidity + years_before_art_init , data = hiv_km)
summary(cox)




cox_step_aic <- stepAIC(cox, direction = "both", trace = TRUE)




hrs <- survminer::ggforest(
  cox_step_aic,
  data = hiv_km,
  main = "Hazard ratio",
  cpositions = c(0.1, 0.22, 0.4, 0.9, 0.01),
  fontsize = 1.0,
  refLabel = "Ref",
  noDigits = 2
) +
  theme_minimal()








ggsave(
  filename = "HRs.png",  # path & name
  plot = last_plot(),        # or your ggplot object
  width = 14,                # width in inches
  height = 10,                # height in inches
  units = "in",              # "in", "cm", or "mm"
  dpi = 300                  # resolution for PNG/PDF
)


#with no interaction
cox2 <- coxph(Surv(person_year, event) ~ Sex + employed + `Education Level` + age_group + `Baseline cd4 count` + `Changed Regimen` + `Marital Status` + Hypertension+`Start Regimen` + `Age at Confirmation` + drinking_alcohol + missed_visits + comorbidity + years_before_art_init , data = hiv_km)
summary(cox2)




cox_step_aic2 <- stepAIC(cox2, direction = "both", trace = TRUE)




hrs2 <- survminer::ggforest(
  cox_step_aic2,
  data = hiv_km,
  main = "Hazard ratio",
  cpositions = c(0.1, 0.22, 0.4, 0.9, 0.01),
  fontsize = 1.0,
  refLabel = "Ref",
  noDigits = 2
) +
  theme_minimal()



#Stop  Regimen Reasons
CT_patientpharmacy |>
  left_join(hiv_data_clean , by = c("UniqueID"="unique_id")) |>
  mutate(start_regimen = case_when(start_regimen %in% c("3TC+EFV+TDF","3TC+DTG+TDF","3TC+AZT+NVP","3TC+D4T+NVP","3TC+NVP+TDF") ~ start_regimen, 
                                   TRUE ~ NA_character_)) |>
  filter(!is.na(StopRegimenReason), !is.na(start_regimen)) |>
  group_by(StopRegimenReason, start_regimen) |>
  summarise(n=n())|>mutate(prop = (n/sum(n))*100) |>
  ggplot(aes(x = reorder(StopRegimenReason, prop), y = prop, fill = start_regimen))+
  geom_col() +
  coord_flip() +
  labs(y = "Persons Living with HIV(%)", 
       x = "Reason for Regimen Stop",
       fill = "Regimen") +
  theme_minimal() +
  scale_fill_brewer(palette = "Set1")  


ggsave("reason_for_regimen_stop.png")


allergies <- CT_allergies_clean |>
  clean_names()|>
  mutate(
    chronic_onset_date = na_if(chronic_onset_date, "N/A"),
    chronic_onset_date = na_if(chronic_onset_date, "n/a"),
    chronic_onset_date = na_if(chronic_onset_date, "NULL"),
    chronic_onset_date = ymd(chronic_onset_date)  # safely converts to Date
  )|>
  arrange(unique_id, chronic_illness_clean, chronic_onset_date ) |>
  group_by(unique_id) |>
  slice(1) |>
  ungroup() |>
  filter(!is.na(chronic_illness_clean)) |>
  left_join(hiv_data_clean, by = "unique_id") |>
  mutate(onset_year = year(chronic_onset_date),
         onset_year = if_else(onset_year == 3017, 2017, onset_year),
         onset_after_art =onset_year - start_year) 

allergies <- allergies |>
  dplyr::select(unique_id, dob_clean, date_confirmed_clean, chronic_onset_date, chronic_illness_clean, start_year, onset_year, exit_year, onset_after_art) |>
  filter(!is.na(onset_after_art))

allergies1 <- allergies |>
  filter(onset_after_art>=0) 

allergies1 |>
  filter(chronic_illness_clean %in% c("Hypertension", "Diabetes", "Asthma", "Thyroid Disease", "Cancer", "Chronic Kidney Disease")) |>
  group_by(chronic_illness_clean, onset_after_art) |>
  summarise(n = n(), .groups = "drop") |>
  ggplot(aes(x = onset_after_art, y = n, color = chronic_illness_clean, group = chronic_illness_clean)) +
  geom_line(size = 1.2) +
  geom_point() +
  labs(
    x = "Time after ART initiation",
    y = "People living with HIV comorbidity",
    color = "HIV Comorbidity"
  ) +
  theme_minimal()

ggsave("chronic_onset.png")

ggsave(filename = "chronic_onset.png",  # path & name
       plot = last_plot(),        # or your ggplot object
       width = 9,                # width in inches
       height = 7,                # height in inches
       units = "in",              # "in", "cm", or "mm"
       dpi = 400,
       bg = "transparent" )



###Adherence####

