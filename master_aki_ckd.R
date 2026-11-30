
Sys.setenv('R_MAX_VSIZE' = 16000000000)  
system("vm_stat")  # macOS
library(pacman)
suppressMessages(
  suppressWarnings(
p_load(
 
  here,tidyr, readr, janitor, dplyr,  fuzzyjoin, readr, readxl,  ggplot2,sf,
  data.table,reshape2, ggplot2, furrr, arsenal, summarytools,nanair,VIM,lubridate,stringr,forcats,treemapify,zip,arrow,purrr,utils,
  epitools,boot,vroom,codigo,duckplyr,hablar,fastDummies,DT,plotly,ggrepel,scales,lme4,lmerTest,mice,Amelia,micemd,MASS,mgcv,glmmTMB,broom.mixed,performance
)
))
## ## Load data
cat("Loading raw data...\n")
data1 <- suppressMessages(
  suppressWarnings(
    vroom("Morbidity and mortality data/morbidity and mortality data part 1.csv")))
data2 <-suppressMessages(
  suppressWarnings(
    vroom("Morbidity and mortality data/morbidity and mortality data part 2.csv")))
data <-rbind(data1, data2)


## MOH 718 reporting rate 

moh_718_rate<-suppressMessages(
  suppressWarnings(vroom("MOH 718 reporting rate.csv")
))|>
  mutate(
    county=gsub(" County","",organisationunitname)
  )|>
  dplyr::select(year=periodid,county, rate=`MOH 718 Inpatient Morbidity and Mortality - Reporting rate`)|>
  group_by(year) |>
  mutate(
    rate1 = ifelse(
      rate == 0 | is.na(rate), 
      rate[county == "Kenya"], 
      rate
    )
  ) |>
  ungroup()|>
  filter(county!="Kenya")
if (interactive()) View(moh_718_rate)
## Subset the data set to get the kidney diseases

## List of all facilities in Kenya as of June 2025
facilities_df <-readxl::read_excel("Geocodes_AllHealthFacilitiesInKenya.xlsx") ## Facilities data
## ICD-11 levels

icd_11<-readxl::read_excel("icd11_cleaned.xlsx")|>
  mutate(Code=str_to_lower(Code))
## icd_10

# icd_10<-read_csv("icd_10_who_codes.csv")|>
#   dplyr::select(`sub-code`,definition)|>
#   mutate(Code=str_to_lower(`sub-code`))

## function for cleaning data
clean_mortality_data <- function(df) {
  df <- df %>%
    # Remove unnecessary columns
    dplyr::select(-any_of(c("Program stage", "Geometry", "Longitude", "Latitude",
                            "Organisation unit"))) %>%
    
    # Convert all character columns to Title Case
    mutate(across(where(is.character), str_to_title)) %>%
    
    # Step-by-step handling of datetime columns
    mutate(`M&MCCoD  Date and time of Death` = str_remove_all(`M&MCCoD  Date and time of Death`, "[zZ]"),
           `M&MCCoD  Date and time of Death` = str_replace_all(`M&MCCoD  Date and time of Death`, "[tT]", " "),
           `M&MCCoD  Date and time of Death` = parse_date_time(`M&MCCoD  Date and time of Death`, 
                                                               orders = c("ymd HMS", "ymd HM", "dmy HMp", "dmy HM", "dmy")),
           `M&MCCoD  Date and time of Death` = with_tz(`M&MCCoD  Date and time of Death`, tzone = "Africa/Nairobi"),
           `Event date` = with_tz(`Event date`, tzone = "Africa/Nairobi"),
           
           `M&MCCoD Demographic Date of Admission` = str_remove_all(`M&MCCoD Demographic Date of Admission`, "[zZ]"),
           `M&MCCoD Demographic Date of Admission` = str_replace_all(`M&MCCoD Demographic Date of Admission`, "[tT]", " "),
           `M&MCCoD Demographic Date of Admission` = parse_date_time(`M&MCCoD Demographic Date of Admission`, 
                                                                     orders = c("ymd HMS", "ymd HM", "dmy HMp", "dmy HM", "dmy")),
           `M&MCCoD Demographic Date of Admission` = with_tz(`M&MCCoD Demographic Date of Admission`, tzone = "Africa/Nairobi"),
           
           `M&MCCoD_Alive_Date of Admission` = str_remove_all(`M&MCCoD_Alive_Date of Admission`, "[zZ]"),
           `M&MCCoD_Alive_Date of Admission` = str_replace_all(`M&MCCoD_Alive_Date of Admission`, "[tT]", " "),
           `M&MCCoD_Alive_Date of Admission` = parse_date_time(`M&MCCoD_Alive_Date of Admission`, 
                                                               orders = c("ymd HMS", "ymd HM", "dmy HMp", "dmy HM", "dmy")),
           `M&MCCoD_Alive_Date of Admission` = with_tz(`M&MCCoD_Alive_Date of Admission`, tzone = "Africa/Nairobi"),
           
           `M&MCCoD_Alive_Date of Discharge` = str_remove_all(`M&MCCoD_Alive_Date of Discharge`, "[zZ]"),
           `M&MCCoD_Alive_Date of Discharge` = str_replace_all(`M&MCCoD_Alive_Date of Discharge`, "[tT]", " "),
           `M&MCCoD_Alive_Date of Discharge` = parse_date_time(`M&MCCoD_Alive_Date of Discharge`, 
                                                               orders = c("ymd HMS", "ymd HM", "dmy HMp", "dmy HM", "dmy")),
           `M&MCCoD_Alive_Date of Discharge` = with_tz(`M&MCCoD_Alive_Date of Discharge`, tzone = "Africa/Nairobi"),
           
           `M&MCCoD  Date and time of Death` = parse_date_time(`M&MCCoD  Date and time of Death`, orders = c("ymd HMS")),
           `M&MCCoD  Date and time of Death` = with_tz(`M&MCCoD  Date and time of Death`, tzone = "Africa/Nairobi")) %>%
    
    # Calculate duration and hours of stay
    mutate(
      duration_stay_in_hospital = case_when(
        `M&MCCoD  Reporting Mode` == "Morbidity" ~ 
          as.numeric(difftime(`M&MCCoD_Alive_Date of Discharge`, 
                              `M&MCCoD_Alive_Date of Admission`, 
                              units = "days")),
        `M&MCCoD  Reporting Mode` != "Morbidity" ~ 
          as.numeric(difftime(`M&MCCoD  Date and time of Death`, 
                              `M&MCCoD_Alive_Date of Admission`, 
                              units = "days")),
        TRUE ~ NA_real_
      ),
      hours_of_stay = case_when(
        `M&MCCoD  Reporting Mode` == "Morbidity" ~ 
          as.numeric(difftime(`M&MCCoD_Alive_Date of Discharge`, 
                              `M&MCCoD_Alive_Date of Admission`, 
                              units = "hours")),
        `M&MCCoD  Reporting Mode` != "Morbidity" ~ 
          as.numeric(difftime(`M&MCCoD  Date and time of Death`, 
                              `M&MCCoD_Alive_Date of Admission`, 
                              units = "hours")),
        TRUE ~ NA_real_
      ),
      
      duration_a=case_when(
        `M&MCCoD Report disease or condition directly leading to death on line a (Time interval type from onset to death)`%in%c("weeks","week","Week","Weeks")~`MCCOD Report disease or condition directly leading to death on line a (Time interval from onset to death)`*7,
        `M&MCCoD Report disease or condition directly leading to death on line a (Time interval type from onset to death)`%in%c("months","month","Month","Months")~`MCCOD Report disease or condition directly leading to death on line a (Time interval from onset to death)`*30.25,
        `M&MCCoD Report disease or condition directly leading to death on line a (Time interval type from onset to death)`%in%c("year","Years","Year","Years")~`MCCOD Report disease or condition directly leading to death on line a (Time interval from onset to death)`*365.25,
        `M&MCCoD Report disease or condition directly leading to death on line a (Time interval type from onset to death)`%in%c("Hour","Hours","hour","hour")~`MCCOD Report disease or condition directly leading to death on line a (Time interval from onset to death)`/24,
        `M&MCCoD Report disease or condition directly leading to death on line a (Time interval type from onset to death)`%in%c("minutes","Minutes","minute","Minute")~`MCCOD Report disease or condition directly leading to death on line a (Time interval from onset to death)`/(60*24),
        TRUE~`MCCOD Report disease or condition directly leading to death on line a (Time interval from onset to death)`
        
        
        
      ),
      
      duration_b=case_when(
        `MCCOD Report chain of events 'due to' (b) in order (Time interval type from onset to death)`%in%c("weeks","week","Week","Weeks")~`M&MCCoD Report chain of events 'due to' (b) in order (Time interval from onset to death)`*7,
        `MCCOD Report chain of events 'due to' (b) in order (Time interval type from onset to death)`%in%c("months","month","Month","Months")~`M&MCCoD Report chain of events 'due to' (b) in order (Time interval from onset to death)`*30.25,
        `MCCOD Report chain of events 'due to' (b) in order (Time interval type from onset to death)`%in%c("year","Years","Year","Years")~`M&MCCoD Report chain of events 'due to' (b) in order (Time interval from onset to death)`*365.25,
        `MCCOD Report chain of events 'due to' (b) in order (Time interval type from onset to death)`%in%c("Hour","Hours","hour","hour")~`M&MCCoD Report chain of events 'due to' (b) in order (Time interval from onset to death)`/24,
        `MCCOD Report chain of events 'due to' (b) in order (Time interval type from onset to death)`%in%c("minute","minutes","Minute","Minutes")~`M&MCCoD Report chain of events 'due to' (b) in order (Time interval from onset to death)`/(60*24),
        TRUE~`M&MCCoD Report chain of events 'due to' (b) in order (Time interval from onset to death)`
        
        
        
      ),
      duration_c=case_when(
        `M&MCCoD Report chain of events 'due to' (c) in order (if applicable) (Time interval type from onset to death)`%in%c("weeks","week","Week","Weeks")~`M&MCCoD Report chain of events 'due to' (c) in order (if applicable) (Time interval from onset to death)`*7,
        `M&MCCoD Report chain of events 'due to' (c) in order (if applicable) (Time interval type from onset to death)`%in%c("months","month","Month","Months")~`M&MCCoD Report chain of events 'due to' (c) in order (if applicable) (Time interval from onset to death)`*30.25,
        `M&MCCoD Report chain of events 'due to' (c) in order (if applicable) (Time interval type from onset to death)`%in%c("year","Years","Year","Years")~`M&MCCoD Report chain of events 'due to' (c) in order (if applicable) (Time interval from onset to death)`*365.25,
        `M&MCCoD Report chain of events 'due to' (c) in order (if applicable) (Time interval type from onset to death)`%in%c("Hour","Hours","hour","hour")~`M&MCCoD Report chain of events 'due to' (c) in order (if applicable) (Time interval from onset to death)`/24,
        `M&MCCoD Report chain of events 'due to' (c) in order (if applicable) (Time interval type from onset to death)`%in%c("Minutes","minutes","Minute","minute")~`M&MCCoD Report chain of events 'due to' (c) in order (if applicable) (Time interval from onset to death)`/(24*60),
        TRUE~`M&MCCoD Report chain of events 'due to' (c) in order (if applicable) (Time interval from onset to death)`
        
        
        
      ),
      duration_days=case_when(
        is.na(duration_a)~coalesce(  duration_b,duration_c,duration_stay_in_hospital),TRUE~duration_a
      ),
      duration_year=duration_days/365.25
    ) %>%
    
    # Handle organisation unit name and event date
    mutate(`Organisation unit name` = ifelse(is.na(`Organisation unit name`), `Organisation unit name`, `Organisation unit name`),
           `Event date` = as.POSIXct(`Event date`, format = "%Y-%m-%d %H:%M:%S", tz = "Africa/Nairobi")) %>%
    
    # Process gender
    rename(gender = "M&MCCoD Sex") %>%
    mutate(gender = str_to_lower(gender)) %>%
    mutate(gender = str_squish(gender),
           gender = case_when(gender == "m" ~ 'male',
                              gender == "f" ~ "female",
                              gender %in% c("unisex", "intersex", "sex") ~ 'intersex',
                              TRUE ~ as.factor(gender)),
           DateTime = as.POSIXct(`M&MCCoD  Date and time of Death`, format = "%Y-%m-%d %H:%M:%S", tz = "Africa/Nairobi"),
           DateTime = if_else(is.na(DateTime), `Event date`, DateTime)) %>%
    
    # Extract year and month
    mutate(Year = year(DateTime),
           Month = format(DateTime, "%b")) %>%
    
    # Process age
    mutate(`Age years` = case_when(
      `M&MCCoD_Alive_Age Unit` == "Years" ~ `M&MCCoD Age`,
      `M&MCCoD_Alive_Age Unit` == "Months" ~ `M&MCCoD Age` / 12,
      `M&MCCoD_Alive_Age Unit` == "Days" ~ `M&MCCoD Age` / 365,
      TRUE ~ `M&MCCoD Age`
    ),
    `Age years` = round(`Age years`, 1),
    `Age years categorical` = cut(
      `Age years`,
      breaks = c(0, 1, 3, 5, 10, 15, 20, 25, 30, 35, 40, 45, 50, 55, 60, 65, 70, 75, 80, 85, 90, 95, Inf),
      labels = c("<1", "1-2", "3-4", "5-9", "10-14", "15-19", "20-24", "25-29", 
                 "30-34", "35-39", "40-44", "45-49", "50-54", "55-59", 
                 "60-64", "65-69", "70-74", "75-79", "80-84", "85-89", "90-94", "95+"),
      right = FALSE,
      include.lowest = TRUE
    ),
    `Age years categorical` = factor(`Age years categorical`, ordered = TRUE)) %>%
    
    # Combine cause of death fields
    mutate(
      `M&MCCoD State the underlying causes (Cause of death)` = case_when(
        trimws(`M&MCCoD State the underlying causes (Cause of death)`) == "" | 
          is.na(`M&MCCoD State the underlying causes (Cause of death)`) ~ 
          coalesce(
            `M&MCCoD Report disease or condition directly leading to death on line a (Cause of death)`,
            `M&MCCoD State the underlying causes Cause of death (ICD-11 Code)`,
            `M&MCCoD Report chain of events 'due to' (b) in order  (Cause of death)`,
            `MCCOD Report chain of events 'due to' (c) in order (if applicable) (Cause of death (free text))`,
            `MCCOD Report chain of events 'due to' (d) in order (if applicable)  (Cause of death (free text))`,
            `M&MCCoD Report chain of events 'due to' (b) in order (Cause of death (free text))`,
            `MCCOD Report chain of events 'due to' (c) in order (if applicable) (Cause of death (free text))`
          ),
        TRUE ~ `M&MCCoD State the underlying causes (Cause of death)`
      )
    ) %>%
    
    # Count causes
    mutate(
      `number of causes of morbidity/mortality` = case_when(
        `M&MCCoD  Reporting Mode` != "Morbidity" ~ 
          (!is.na(`M&MCCoD State the underlying causes (Cause of death)`) & 
             nchar(`M&MCCoD State the underlying causes (Cause of death)`) > 0) +
          (!is.na(`M&MCCoD Report chain of events 'due to' (b) in order  (Cause of death)`) & 
             nchar(`M&MCCoD Report chain of events 'due to' (b) in order  (Cause of death)`) > 0) +
          (!is.na(`M&MCCoD Report chain of events 'due to' (c) in order (if applicable) (Cause of death)`) & 
             nchar(`M&MCCoD Report chain of events 'due to' (c) in order (if applicable) (Cause of death)`) > 0) +
          (!is.na(`M&MCCoD Report chain of events 'due to' (d) in order (if applicable) (Cause of death (free text))`) & 
             nchar(`M&MCCoD Report chain of events 'due to' (d) in order (if applicable) (Cause of death (free text))`) > 0),
        `M&MCCoD  Reporting Mode` == "Morbidity" ~ 
          (!is.na(`M&MCCoD_Alive_Primary diagnosis`) & 
             nchar(`M&MCCoD_Alive_Primary diagnosis`) > 0) +
          (!is.na(`M&MCCoD_Alive_Other Diagnosis B`) & 
             nchar(`M&MCCoD_Alive_Other Diagnosis B`) > 0) +
          (!is.na(`M&MCCoD_Alive_Other Diagnosis C`) & 
             nchar(`M&MCCoD_Alive_Other Diagnosis C`) > 0),
        TRUE ~ NA_integer_
      )
    ) %>%
    
    # Standardize reporting mode
    mutate(`M&MCCoD  Reporting Mode` = case_when(
      `M&MCCoD  Reporting Mode` == "Mortality-Option" ~ "Mortality",
      TRUE ~ `M&MCCoD  Reporting Mode`
    ),
    `M&MCCoD  Reporting Mode` = case_when(
      `M&MCCoD  Reporting Mode` == "" & 
        !is.na(`M&MCCoD Report disease or condition directly leading to death on line a (Cause of death)`) ~ "Mortality",
      `M&MCCoD  Reporting Mode` == "" & 
        !is.na(`M&MCCoD_Alive_Primary diagnosis (Code)`) ~ "Morbidity",
      TRUE ~ `M&MCCoD  Reporting Mode`
    )) %>%
    
    # Process codes
    mutate(
      Code = case_when(
        !is.na(`M&MCCoD_Alive_Primary diagnosis (Code)`) & 
          `M&MCCoD_Alive_Primary diagnosis (Code)` != "" ~ 
          `M&MCCoD_Alive_Primary diagnosis (Code)`,
        !is.na(`M&MCCoD Report disease or condition directly leading to death on line a (Code)`) & 
          `M&MCCoD Report disease or condition directly leading to death on line a (Code)` != "" ~ 
          `M&MCCoD Report disease or condition directly leading to death on line a (Code)`,
        TRUE ~ NA_character_
      ),
      Cleaned_Code = case_when(
        str_detect(Code, "&") & str_detect(Code, "\\(") ~
          paste(str_extract(Code, "^[^&]+"), str_extract(Code, "\\(([^)]+)\\)", group = 1)),
        str_detect(Code, "&") ~ str_extract(Code, "^[^&]+"),
        str_detect(Code, "/") & str_detect(Code, "\\(") ~
          paste(str_extract(Code, "^[^/]+"), str_extract(Code, "\\(([^)]+)\\)", group = 1)),
        str_detect(Code, "/") ~ str_extract(Code, "^[^/]+"),
        str_detect(Code, "\\(") ~ str_extract(Code, "\\(([^)]+)\\)", group = 1),
        TRUE ~ Code
      ),
      Cleaned_Code = str_trim(Cleaned_Code),
      Final_Code = case_when(
        !is.na(Cleaned_Code) & Cleaned_Code != "" ~ Cleaned_Code,
        !is.na(`M&MCCoD State the underlying causes Cause of death (ICD-11 Code)`) & 
          `M&MCCoD State the underlying causes Cause of death (ICD-11 Code)` != "" ~ 
          `M&MCCoD State the underlying causes Cause of death (ICD-11 Code)`,
        TRUE ~ NA_character_
      ),
      Final_Code = str_trim(Final_Code)
    ) %>%
    
    # Special case for D36.7
    mutate(Final_Code = case_when(
      `M&MCCoD Report disease or condition directly leading to death on line a (Cause of death)` == "D36.7" ~ "D36.7",
      TRUE ~ Final_Code
    )) %>%
    
    # Standardize cause of death terms and codes
    mutate(
      `M&MCCoD Report disease or condition directly leading to death on line a (Cause of death)` = case_when(
        `M&MCCoD Report disease or condition directly leading to death on line a (Cause of death)` == "Ge" ~ "Gastro Enteritis",
        `M&MCCoD Report disease or condition directly leading to death on line a (Cause of death)` %in% c("DKA", "Dka") ~ "Diabetic Keto-Acidosis", 
        `M&MCCoD Report disease or condition directly leading to death on line a (Cause of death)` == "Ptb" ~ "Pulmonary Tuberculosis",
        `M&MCCoD Report disease or condition directly leading to death on line a (Cause of death)` == "Rvd" ~ "Respiratory Viral Disease",
        `M&MCCoD Report disease or condition directly leading to death on line a (Cause of death)` == "Cva" ~ "Cerebrovascular Accident",
        `M&MCCoD Report disease or condition directly leading to death on line a (Cause of death)` == "Delivery By Elective Caesarean Section" ~ "Delivery By Emergency Caesarean Section",
        `M&MCCoD Report disease or condition directly leading to death on line a (Cause of death)` == "Ccf" ~ "Congestive Cardiac Failure",
        TRUE ~ `M&MCCoD Report disease or condition directly leading to death on line a (Cause of death)`
      ),
      `M&MCCoD State the underlying causes Cause of death (ICD-11 Code)` = case_when(
        `M&MCCoD State the underlying causes Cause of death (ICD-11 Code)` == "" ~ coalesce(
          `M&MCCoD State the underlying causes Cause of death (ICD-11 Code)`,
          `M&MCCoD Report chain of events 'due to' (b) in order  (Cause of death)`,
          `M&MCCoD Report chain of events 'due to' (c) in order (if applicable) (Cause of death)`,
          `M&MCCoD Report chain of events 'due to' (d) in order (if applicable) (Cause of death (free text))`
        ),
        TRUE ~ `M&MCCoD State the underlying causes Cause of death (ICD-11 Code)`
      ),
      `M&MCCoD State the underlying causes Cause of death (ICD-11 Code)` = case_when(
        `M&MCCoD Report disease or condition directly leading to death on line a (Cause of death)` == "Gastritis" ~ "Da42.Z",
        `M&MCCoD Report disease or condition directly leading to death on line a (Cause of death)` == "D36.7" ~ "D36.7",
        TRUE ~ `M&MCCoD State the underlying causes Cause of death (ICD-11 Code)`
      )
    ) %>%
    
    # Final code cleaning
    mutate(
      Final_Code = str_replace(Final_Code, "[/,\\\\\\s].*$", ""),
      Final_Code = str_trim(Final_Code),
      Final_Code = str_to_lower(Final_Code)
    )|>
    left_join(icd_11,
              by=c("Final_Code"="Code"))
    
  return(df)
}
prepare_population <- function(proj_pop, census_age_0_4) {
  # split 0-4 into 0-1 and 1-4 using census proportions
  split_props <- census_age_0_4 %>%
    filter(SubCounty == "ALL", Age %in% c(0, "0 - 4")) %>%
    dplyr:: select(-Total, -SubCounty) %>%
    pivot_longer(cols = -c(County, Age), names_to = "gender", values_to = "total") %>%
    pivot_wider(names_from = Age, values_from = total) %>%
    mutate(props_0_1 = `0` / `0 - 4`, props_1_4 = 1 - props_0_1,
           County = str_to_title(gsub("/", " ", County))) %>%
    dplyr::select(County, gender, props_0_1, props_1_4)
  
  split_0_4 <- proj_pop %>%
    filter(Age == "0-4") %>%
    mutate(county = case_when(
      county == "Elgeyo-\nMarakwet" ~ "Elgeyo Marakwet",
      county == "Tharaka-Nithi"     ~ "Tharaka Nithi",
      county == "Taita-Taveta"      ~ "Taita Taveta",
      county == "Trans-Nzoia"       ~ "Trans Nzoia",
      county == "Nairobi City"      ~ "Nairobi",
      TRUE ~ county
    )) %>%
    left_join(split_props, by = c("county" = "County", "gender")) %>%
    filter(!is.na(props_0_1)) %>%
    rowwise() %>%
    mutate(value_0 = population * props_0_1, value_1_4 = population * props_1_4) %>%
    ungroup() %>%
    dplyr:: select(-population, -props_0_1, -props_1_4, -Age) %>%
    pivot_longer(cols = c(value_0, value_1_4), names_to = "Age", values_to = "population") %>%
    mutate(Age = ifelse(Age == "value_0", "0 - 1", "1-4"))
  
  age_levels <- c("0 - 1", "1-4", "5-9", "10-14", "15-19", "20-24",
                  "25-29", "30-34", "35-39", "40-44", "45-49",
                  "50-54", "55-59", "60-64", "65-69", "70-74", "75-79", "80+")
  
  combined <- bind_rows(split_0_4, proj_pop %>% filter(Age != "0-4" & gender != "Total")) %>%
    mutate(gender = tolower(gender),
           Age = factor(Age, levels = age_levels, ordered = TRUE),
           county = case_when(
             county %in% c("Elgeyo-\nMarakwet", "Elgeyo \nMarakwet") ~ "Elgeyo Marakwet",
             county == "Tharaka-Nithi"  ~ "Tharaka Nithi",
             county == "Taita-Taveta"   ~ "Taita Taveta",
             county == "Trans-Nzoia"    ~ "Trans Nzoia",
             county == "Nairobi City"   ~ "Nairobi",
             TRUE ~ county
           )) %>%
    group_by(year) %>%
    mutate(weights = population / sum(population, na.rm = TRUE)) %>%
    ungroup()
  return(combined)
}

# Core rate calculation function (for both mortality and morbidity)
compute_rates <- function(agg_data, pop_data, adj_factors, rate_type = "mortality") {
  # agg_data must have columns: county, year (numeric), age_grouped, gender, count
  if (!"count" %in% names(agg_data)) stop("agg_data must have 'count' column")
  if (!"age_grouped" %in% names(agg_data)) {
    if ("Age years categorical" %in% names(agg_data))
      agg_data <- rename(agg_data, age_grouped = `Age years categorical`)
    else stop("age_grouped column missing")
  }
  
  # Prepare population (year as character)
  pop_dt <- pop_data %>%
    mutate(year = as.character(year)) %>%
    as.data.table()
  agg_dt <- agg_data %>%
    mutate(Year = as.character(Year)) %>%
    as.data.table()
  
  # Join with population
  df <- pop_dt[agg_dt, on = c(county = "county",
                              Age = "age_grouped",
                              year = "Year",
                              gender = "gender"),
               nomatch = NA] %>%
    as_tibble()
  
  # Clean adjustment factors
  adj_clean <- adj_factors %>%
    mutate(across(c(weights_by_facility, `weights by_level_4_6`,
                    weght_by_bedcapacity, weight_by_catchment_pop),
                  ~ ifelse(is.na(.) | . <= 0, 1, .))) %>%
    group_by(county) %>%
    summarise(
      weights_by_facility = mean(weights_by_facility, na.rm = TRUE),
      `weights by_level_4_6` = mean(`weights by_level_4_6`, na.rm = TRUE),
      weght_by_bedcapacity = mean(weght_by_bedcapacity, na.rm = TRUE),
      weight_by_catchment_pop = mean(weight_by_catchment_pop, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(across(-county, ~ ifelse(is.na(.) | . <= 0, 1, .)))
  
  df <- df %>% left_join(adj_clean, by = "county")
  
  # Compute weighted counts
  df <- df %>%
    mutate(
      weighted_count = round(count / weights_by_facility, 0),
      weighted_count_level4_6 = round(count / `weights by_level_4_6`, 0),
      weighted_count_bed_cap = round(count / weght_by_bedcapacity, 0),
      weighted_count_pop_catchment = round(count / weight_by_catchment_pop, 0)
    ) %>%
    mutate(across(starts_with("weighted"), ~ ifelse(.x < 0 | is.na(.x), NA_integer_, .x)))
  
  # Rates per 100,000
  if (rate_type == "mortality") {
    df <- df %>%
      mutate(
        rate_raw = round(count / population * 1e5, 2),
        rate_weighted = round(weighted_count / population * 1e5, 2),
        rate_keph4_6 = round(weighted_count_level4_6 / population * 1e5, 2),
        rate_bed_cap = round(weighted_count_bed_cap / population * 1e5, 2),
        rate_catchment = round(weighted_count_pop_catchment / population * 1e5, 2)
      )
  } else {
    df <- df %>%
      mutate(
        prev_raw = round(count / population * 1e5, 2),
        prev_weighted = round(weighted_count / population * 1e5, 2),
        prev_keph4_6 = round(weighted_count_level4_6 / population * 1e5, 2),
        prev_bed_cap = round(weighted_count_bed_cap / population * 1e5, 2),
        prev_catchment = round(weighted_count_pop_catchment / population * 1e5, 2)
      )
  }
  
  # Poisson confidence intervals (safe)
  df <- df %>%
    rowwise() %>%
    mutate(
      raw_lower = if (is.na(count) || count <= 0) NA_real_
      else pois.exact(count)[1, "lower"] / population * 1e5,
      raw_upper = if (is.na(count) || count <= 0) NA_real_
      else pois.exact(count)[1, "upper"] / population * 1e5,
      weighted_lower = if (is.na(weighted_count) || weighted_count <= 0) NA_real_
      else pois.exact(weighted_count)[1, "lower"] / population * 1e5,
      weighted_upper = if (is.na(weighted_count) || weighted_count <= 0) NA_real_
      else pois.exact(weighted_count)[1, "upper"] / population * 1e5
    ) %>%
    ungroup()
  
  return(df)
}



## Apply the function to data


dfs_df<-clean_mortality_data (data)
hist(dfs_df$duration_days)

## Filter the disease of interest to perform analysis Acute kidney injury and chronic injury disease


 aki_ckd<-dfs_df|>
  
  filter(grepl("gb60|gb61", Final_Code
               ))|>
  mutate(`Organisation unit code`=as.character(`Organisation unit code`))|>
  left_join(facilities_df|>
              mutate(keph_level_name=case_when(code==13939~"Level 6",TRUE~keph_level_name)
                         ),
                            by=c("Organisation unit code"="code"))|>
  
  ## Ensure age group matched well
  mutate(
    `Age years categorical` = case_when(
      `Age years categorical` %in% c("1-2", "3-4") ~ "1-4",
      `Age years categorical` == "<1" ~ "0 - 1",
      `Age years categorical` %in% c("80-84", "85-89", "90-94", "95+") ~ "80+",
      TRUE ~ `Age years categorical`
    ),
    
    county=case_when(county=="Muranga"~"Murang'a",
                     TRUE~county),
    age_category1=case_when(
      `Age years`<=12~"Child",TRUE~"Adult"
    )
  )
table(aki_ckd$age_category1)

# saveRDS(aki_ckd,"aki_ckd.rds")
n_distinct(aki_ckd$county)
subet_facilities<-aki_ckd|>distinct(`Organisation unit code`,.keep_all = TRUE)

if (interactive()) View(subet_facilities)


facilities_reported<-subet_facilities|>
  count(county,keph_level_name)
 
## Overall distribution of facilities in each County by level
keph_level<-readxl::read_excel("Burden of Disease Analysis-database.xlsx", sheet = "keph_level_facilities_county")
## Combine the keph levels reported and what is actual facilities in the county

weight5<-facilities_reported|>
  left_join(keph_level,
            by=c("county", "keph_level_name"="keph_level"))|>
  mutate(
    weights_all=n/number
  )


## Overall weightings dataset without considering the case from all tracker data
weightings<-fread("Data for analysis HBTAP/Burden of Disease Analysis - facilityweights.csv")
## Population csv data frame

# population<-fread("populations.csv")

# population<-vroom("../Burden-of-disease-estimation/Life_Expenctancy (1).csv")
population<-suppressMessages(
  suppressWarnings(fread(
  "http://warehouse.cema.africa/api/v2/dataset/life-expenctancy/CKmbjJIQYe0?fmt=csv"
)))|>
  mutate(age_group=case_when(age_group=="<1"~"0 - 1",
                             TRUE~age_group
                             ),
         
         
         age_group=case_when(age_group%in%c("14-Oct","Oct-14","oct-14","14-oct")~"10-14",
                             age_group%in%c("4-Jan","4-jan","Jan-4","jan-4")~"1-4",
                             age_group%in%c("5-Sept","5-sept","Sept-5","sept-5","9-May","may-9","May-9","9-may")~"5-9",
                             TRUE~age_group
         
         )
)
table(population$age_group)
# Load county boundaries
library(sf)
library(stringr)
county_shp <-rKenyaCensus:: KenyaCounties_SHP %>%
  st_as_sf() %>%
  mutate(County = as.character(County),
         County=gsub("/"," ",County),
         County=str_to_title(County),
         County=case_when(County=="Nairobi City"~"Nairobi",TRUE~County
         ),
         County=gsub("-"," ",County)
  )


  ## Cases by method 1
   
   wighted_by_facility<-aki_ckd|>
    
     mutate(number=1)|>
     filter(grepl("gb60",Final_Code))|> ## Acute Kidney injury
     group_by(
       county,
       Year, 
       gender,
       keph_level_name,
       `Age years categorical`,
       `M&MCCoD  Reporting Mode`
     )|>
     summarise(cases=sum(number))|>
     ungroup()|>
     
     mutate(`M&MCCoD  Reporting Mode`=case_when(`M&MCCoD  Reporting Mode`%in%c("Mortality",  "Bid", "Unknown")~"Mortality", TRUE~`M&MCCoD  Reporting Mode`))|>
     
     
     left_join(
       weightings|>
         dplyr::select(county,
                `Keph level`,
                weights_by_facility),
       # filter(!is.na(weights_by_facility)), 
       by=c("county","keph_level_name"="Keph level")
     )|>
     mutate(
       facility_weights=case_when(is.na(weights_by_facility)~1,TRUE~weights_by_facility),
       
       cases_weighted=round(cases/weights_by_facility,0))|>
     group_by(county,gender, `Age years categorical`, Year,`M&MCCoD  Reporting Mode`)|>
     
     
     summarise(
       cases_total=sum(cases,na.rm = T),
       estimated_cases_total=sum( cases_weighted, na.rm = T)
     )|>
     left_join(population|>
                 group_by( county, year_le, age_group, sex)|>
                 summarise(pop=sum(population))|>
                 ungroup()|>
                 mutate(county=case_when(county=="Elgeyo-\n Marakwet"~"Elgeyo Marakwet",TRUE~county)),
               
               by=c("county","Year"="year_le","Age years categorical"="age_group","gender"="sex"))
   
   
 ## National level cases by 
 
 plot_data <-wighted_by_facility|>
   group_by(Year,`M&MCCoD  Reporting Mode`)|>
   summarise(
     cases=sum(cases_total),
     
     cases_total_estimated=sum(estimated_cases_total)
   )|>
   ungroup()
 
 # Reshape to long format for easier plotting
 plot_data_long <- plot_data |>
   tidyr::pivot_longer(
     cols = c(cases, cases_total_estimated),
     names_to = "metric",
     values_to = "count"
   )|>na.omit()
 
 ggplot(plot_data_long, aes(x = Year, y = count, colour = metric, group = metric)) +
   geom_line(linewidth = 1) +
   geom_point(size = 2) +
   facet_wrap(~ `M&MCCoD  Reporting Mode`, scales = "free_y") +
   labs(
     title = "Reported vs Estimated Cases by Year of Acute Kidney Injury",
     y = "Number of cases",
     colour = "Metric"
   ) +
   theme_minimal()
 ggplot(plot_data|>na.omit(), aes(x = factor(Year))) +
   geom_bar(aes(y = cases, fill = "Reported"), stat = "identity", position = "dodge") +
   geom_bar(aes(y = cases_total_estimated, fill = "Estimated"), stat = "identity", position = "dodge") +
   facet_wrap(~ `M&MCCoD  Reporting Mode`) +
   labs(
     title = "Annual Cases by Reporting Mode",
     x = "Year",
     y = "Number of cases",
     fill = "Type"
   ) +
   theme_minimal()
 
 
 ## Method 2 
 wighted_by_facility2<-aki_ckd|>
   mutate(number=1)|>
   filter(grepl("gb60",Final_Code))|> ## Acute Kidney injury
   group_by(
     county,
     Year, 
     gender,
     keph_level_name,
     `Age years categorical`,
     `M&MCCoD  Reporting Mode`,
     age_category1
   )|>
   summarise(cases=sum(number))|>
   ungroup()|>
   
   mutate(`M&MCCoD  Reporting Mode`=case_when(`M&MCCoD  Reporting Mode`%in%c("Mortality",  "Bid", "Unknown")~"Mortality", TRUE~`M&MCCoD  Reporting Mode`))|>
   
   
   left_join(
     weightings|>
       dplyr::select(county, `Keph level`, weight_by_catchment_pop)|>
       filter(!is.na( weight_by_catchment_pop)), 
     by=c("county","keph_level_name"="Keph level")
   )|>
   mutate(
     facility_weights=case_when(is.na(weight_by_catchment_pop)~1,TRUE~weight_by_catchment_pop),
     
     cases_weighted=round(cases/weight_by_catchment_pop,0))|>
   group_by(county,gender, `Age years categorical`, Year,`M&MCCoD  Reporting Mode`)|>
   
   
   summarise(
     cases_total=sum(cases,na.rm = T),
     estimated_cases_total=sum( cases_weighted, na.rm = T)
   )|>
   left_join(population|>
               group_by( county, year_le,age_group, sex)|>
               summarise(pop=sum(population))|>
               ungroup()|>
               mutate(county=case_when(county=="Elgeyo-\n Marakwet"~"Elgeyo Marakwet",TRUE~county)),
             
             
             by=c("county","Year"="year_le","Age years categorical"="age_group", "gender"="sex"))
 
 
 
 ### Methods 3
 
 
 wighted_by_facility3<-aki_ckd|>
   mutate(number=1)|>
   filter(grepl("gb60",Final_Code))|> ## Acute Kidney injury
   group_by(
     county,
     Year, 
     gender,
     keph_level_name,
     `Age years categorical`,
     `M&MCCoD  Reporting Mode`
   )|>
   summarise(cases=sum(number))|>
   ungroup()|>
   
   mutate(`M&MCCoD  Reporting Mode`=case_when(`M&MCCoD  Reporting Mode`%in%c("Mortality",  "Bid", "Unknown")~"Mortality", TRUE~`M&MCCoD  Reporting Mode`),
   )|>
   
   
   left_join(
     weightings|>
      dplyr:: select(county, weght_by_bedcapacity)|>filter(!is.na(weght_by_bedcapacity)),
     
     by=c("county")
   )|>
   mutate(
     
     cases_weighted=round(cases/weght_by_bedcapacity,0))|>
   group_by(county,gender, `Age years categorical`, Year,`M&MCCoD  Reporting Mode`)|>
   
   
   summarise(
     cases_total=sum(cases,na.rm = T),
     estimated_cases_total=sum( cases_weighted, na.rm = T)
   )|>
   ungroup()|>
   left_join(population|>
               group_by( county, age_group, year_le, sex)|>
               summarise(pop=sum(population))|>
               ungroup()|>
               mutate(county=case_when(county=="Elgeyo-\n Marakwet"~"Elgeyo Marakwet",TRUE~county)),
             
             by=c("county","Year"="year_le", "gender"="sex","Age years categorical"="age_group"))
 
 
## Weight by level 4 to level 6 health facilities reporting rate.
 wighted_by_facility_1b<-aki_ckd|>
   mutate(number=1)|>
   filter(grepl("gb60",Final_Code))|> ## Acute Kidney injury
   group_by(
     county,
     Year, 
     gender,
     keph_level_name,
     `Age years categorical`,
     `M&MCCoD  Reporting Mode`,age_category1
   )|>
   summarise(cases=sum(number))|>
   ungroup()|>
   
   mutate(`M&MCCoD  Reporting Mode`=case_when(`M&MCCoD  Reporting Mode`%in%c("Mortality",  "Bid", "Unknown")~"Mortality", TRUE~`M&MCCoD  Reporting Mode`),
   )|>
   
   
   left_join(
     weightings|>
       dplyr:: select(county, `weights by_level_4_6`)|>filter(!is.na(`weights by_level_4_6`)),
     
     by=c("county")
   )|>
   mutate(
     
     cases_weighted=round(cases/`weights by_level_4_6`,0))|>
   group_by(county,gender, `Age years categorical`, Year,`M&MCCoD  Reporting Mode`)|>
   
   
   summarise(
     cases_total=sum(cases,na.rm = T),
     estimated_cases_total=sum( cases_weighted, na.rm = T)
   )|>
   ungroup()|>
   left_join(population|>
               group_by( county, age_group, year_le, sex)|>
               summarise(pop=sum(population))|>
               ungroup()|>
               mutate(county=case_when(county=="Elgeyo-\n Marakwet"~"Elgeyo Marakwet",TRUE~county)),
             
             by=c("county","Year"="year_le", "gender"="sex","Age years categorical"="age_group"))|>
   rename(level4_level6_method=estimated_cases_total)
 
 
 
 
## Method 5 using the facilities only that handled cases for renal
 
 weighting_moh718_reporting<-aki_ckd|>
   mutate(number=1)|>
   filter(grepl("gb60",Final_Code))|> ## Acute Kidney injury
   group_by(
     county,
     Year, 
     gender,
     keph_level_name,
     `Age years categorical`,
     `M&MCCoD  Reporting Mode`
   )|>
   summarise(cases=sum(number))|>
   ungroup()|>
   
   mutate(`M&MCCoD  Reporting Mode`=case_when(`M&MCCoD  Reporting Mode`%in%c("Mortality",  "Bid", "Unknown")~"Mortality", TRUE~`M&MCCoD  Reporting Mode`),
   )|>          left_join(
                                moh_718_rate,
                                by=c("Year"="year",
                                     "county")
                              )|>
   mutate(
     
     cases_weighted=round(cases/(rate1/100),0))|>
   group_by(county,gender, `Age years categorical`, Year,`M&MCCoD  Reporting Mode`)|>
   
   
   summarise(
     cases_total=sum(cases,na.rm = T),
     estimated_cases_total=sum( cases_weighted, na.rm = T)
   )|>
   ungroup()|>
   left_join(population|>
               group_by( county, age_group, year_le, sex)|>
               summarise(pop=sum(population))|>
               ungroup()|>
               mutate(county=case_when(county=="Elgeyo-\n Marakwet"~"Elgeyo Marakwet",TRUE~county)),
             
             by=c("county","Year"="year_le", "gender"="sex","Age years categorical"="age_group"))|>
   rename(MOH_718_reporting_rate=estimated_cases_total)
 

 
 ## Combine the data into one 
 
   comb_data<-wighted_by_facility|>
   left_join(
     wighted_by_facility2|>
       dplyr::select(-cases_total, -pop)|>
       rename(mtd2=estimated_cases_total),
     
     by=c("county",  "gender", "Age years categorical", "Year" ,"M&MCCoD  Reporting Mode"))|>
   left_join(
     wighted_by_facility3|>
       dplyr::select(-cases_total, -pop)|>
       rename(mtd3=estimated_cases_total),
     
     by=c("county",  "gender", "Age years categorical" , "Year" ,"M&MCCoD  Reporting Mode"))|>
     left_join(
       wighted_by_facility_1b|>
         dplyr::select(-cases_total, -pop),
       by=c("county","Year", "gender","Age years categorical","M&MCCoD  Reporting Mode")
     )|>
     left_join(
       weighting_moh718_reporting|>
         dplyr::select(-cases_total, -pop),
       by=c("county","Year", "gender","Age years categorical","M&MCCoD  Reporting Mode")
         
     )

   
  ## Inspect rows with many inf
# bad <-comb_data|>filter(if_any(where(is.numeric), is.infinite))
#   comb_data<-   comb_data|> mutate(across(where(is.numeric), ~ ifelse(is.infinite(.), NA, .)))
#    
#   
  
  # 1. Replace Inf with NA
  combined <- comb_data %>%
    mutate(across(where(is.numeric), ~ ifelse(is.infinite(.), NA, .)))

  # FIX (2026-08-25): age_category1 is computed on `aki_ckd` early in this
  # file (Child/Adult from raw `Age years`) but doesn't survive the join
  # chain that builds comb_data/combined (joins are keyed on county/gender/
  # "Age years categorical"/Year/Reporting Mode, not age_category1). Re-derive
  # it here from "Age years categorical", using the same bucket->numeric->
  # Child/Adult pattern already used (and trusted) later in run_burden_analysis().
  combined <- combined %>%
    mutate(age_category1 = ifelse(
      as.numeric(stringr::str_extract(`Age years categorical`, "^\\d+")) <= 12,
      "Child", "Adult"
    ))

  # 2. Compute age-category population + cases, and rates.
  # NOTE (fixed 2026-08-27): this previously referenced cases_unadjusted/
  # deaths_unadjusted/dalys_unadjusted, none of which exist on `combined` -
  # `combined` only carries case-ESTIMATION columns (cases_total plus the
  # method1-5 weighted estimates), not a morbidity/mortality/DALY split -
  # that join was never built in this function's scope. Deaths/DALYs/
  # Mortality_per_100k/DALY_rate_per_100k are left out below rather than
  # guessed at; add them once `combined` actually carries a deaths/DALY
  # column (see the DALY pipeline in the other INTERV-*.R scripts for the
  # pattern) instead of computing an unadjusted-case-count DALY estimate.
  age_summary <- combined %>%
    group_by(age_category1) %>%
    summarise(
      Population = sum(pop, na.rm = TRUE),
      Cases = sum(cases_total, na.rm = TRUE),
      Prevalence_per_100k = round((Cases / Population) * 1e5, 2),
      .groups = "drop"
    )

  # 3. Average life expectancy per age category (from population data).
  # age_numeric doesn't exist on `population` - derive it from age_group the
  # same way age_category1 is derived from `Age years categorical` above.
  age_life_exp <- population %>%
    mutate(age_category1 = ifelse(
      as.numeric(stringr::str_extract(age_group, "^\\d+")) <= 12,
      "Child", "Adult"
    )) %>%
    group_by(age_category1) %>%
    summarise(avg_life_expectancy = mean(life_expectancy, na.rm = TRUE))

  # 4. Combine
  age_summary <- age_summary %>%
    left_join(age_life_exp, by = "age_category1")
  print(age_summary)
  
## Summary for cases by year
comb_data|>group_by(Year)|>reframe(mn=sum(cases_total),mtd1=sum(estimated_cases_total),
                                      mtd2=sum(mtd2), md3=sum(mtd3),
                                      md4=sum(level4_level6_method),
                                      moh_718=sum(MOH_718_reporting_rate))
 
 
 ## Prevalence of the cases by the methods per 100,000 =====================================================
 comb_data1<-comb_data|>
  filter(`M&MCCoD  Reporting Mode`=="Morbidity")|>
   group_by(
     county,
     Year,
     gender,
     `Age years categorical`
   )|>
   
   summarise(case=sum(cases_total),
             method1_cases=sum(estimated_cases_total),
             method2_cases=sum(mtd2),
             method3_cases=sum(mtd3),
             method_1b=sum(level4_level6_method),
             prevalence_akd=round(case/sum(pop)*1e+05,3),
             prevalence_method1=round(method1_cases/sum(pop)*1e+05,3),
             prevalence_method2=round(method2_cases/sum(pop)*1e+05,3),
             prevalence_method3=round(method3_cases/sum(pop)*1e+05,3),
             prevalence_ak1_method_level4_6_fac=round(method_1b/sum(pop)*1e+05,3),
             prevalence_mtd_moh718=round(MOH_718_reporting_rate/sum(pop)*1e+05,3)
   )|>
   ungroup()|>
  
  
  ## YLD computation using the prevalence and disability weight methods 0.051 ==============================
  
  mutate(yld_akd=prevalence_akd*0.051, ## Article is Joshua Solomon
         yld_mtd1=prevalence_method1*0.051,
         yld_mtd1_b=prevalence_ak1_method_level4_6_fac*0.051,
         yld_mtd2=prevalence_method2*0.051,
         yld_mtd3=prevalence_method3*0.051,
         yld_mtd5_moh718=prevalence_mtd_moh718*0.051
         
         
         )

 ## Mortality data  
 comb_data2<-comb_data|>
   filter(`M&MCCoD  Reporting Mode`=="Mortality")|>
   
   summarise(deaths=sum(cases_total),
             method1_deaths=sum(estimated_cases_total),
             method2_deaths=sum(mtd2),
             method3_deaths=sum(mtd3),
             method_level4_6=sum(level4_level6_method),
             MOH_718_reporting_rate=sum(MOH_718_reporting_rate)
             
   )|>
   ungroup()|>
   left_join(
     population,
     by=c("county",
          "gender"="sex",
          "Age years categorical"="age_group",
          "Year"="year_le")
   )|>
   
   mutate(
     
     ## Unadjusted cases
     
     yll=deaths*life_expectancy,
     
     ## adjusted cases
     yll_method1=method1_deaths*life_expectancy,
     yll_method1b=method_level4_6*life_expectancy,
     yll_method2=method2_deaths*life_expectancy,
     yll_method3=method3_deaths* life_expectancy,
     yll_method5=MOH_718_reporting_rate*life_expectancy

   )

 
 
 
 ## Combine the data set for
 aki_df<-comb_data1|>
   left_join(
     comb_data2,
     by=c("county","Year","gender","Age years categorical")
   )|>
   ## Compute the DALYs
   mutate(
     DALYs_unadjusted=yll+yld_akd,
     DALYs_mtd1=yll_method1+yld_mtd1,
     DALYs_mtd1b= yll_method1b+yld_mtd1_b,
     DALYs_mtd2=yll_method2+ yld_mtd2,
     DALYs_mtd3=yll_method3+yld_mtd3,
     DALYs_mtd5=yll_method5+yld_mtd5_moh718
     
   )|>
   filter(Year!=2026)
 

 sum(aki_df$MOH_718_reporting_rate,na.rm = T)
 
 # fwrite(aki_df, "Acute kidney disease bod.csv")
 
#  dfs_df|>
#    filter(
#      grepl("1d2", Final_Code))->dengue
#   
# View(dengue)

 ## Method for bayesian Hierarchical model for estimating the bod for AKI
 # 
 # 
 # 
 # 
 # 
 # icd_11|>View()
 # sum(is.na(aki_ckd$gender))
 
 ## aki generate the the 
 
 
 
 
 
 
 ### Chronic Kidney Disease

 dw<-fread("Data for analysis HBTAP/ckd_dw.csv")|>
   mutate(stage = str_extract(sequela_name, "(?i)Stage\\s+[\\d-]+"))
 
 library(fuzzyjoin)
 library(dplyr)
 
 # Add a unique row ID
 
 ckd<-aki_ckd|>
   filter(grepl("gb61",Final_Code, ignore.case = FALSE))|>
   unite(
     col = "secondary_causes",
     Level6,
     `M&MCCoD Other significant conditions contributing to death (time interval can be included in brackets after the condition`,
     `M&MCCoD_Alive_Other Diagnosis A`,
     `M&MCCoD_Alive_Other Diagnosis B`,
     `M&MCCoD Report chain of events 'due to' (b) in order  (Cause of death)`,
     `M&MCCoD Report chain of events 'due to' (c) in order (if applicable) (Cause of death)`,
     sep = " ; ",
     na.rm = TRUE,
     remove = FALSE
   )
 
 ckd <- ckd %>%
   mutate(row_id = row_number())
 
 ckd_matched <- ckd %>%
   stringdist_left_join(
     dw,
     by = c("secondary_causes" = "sequela_name"),
     method = "jw",
     max_dist = 0.33,
     distance_col = "dist"
   ) %>%
   group_by(row_id) %>%
   slice_min(order_by = dist, n = 1, with_ties = FALSE) %>%
   ungroup() %>%
  dplyr:: select(-row_id)|>   # remove helper column if desired
   mutate(
     mean=case_when(Level6=="Chronic kidney disease, stage 5"~0.571,
                    Level6=="Chronic kidney disease, stage 4"~0.104,
                    TRUE~mean)
   )|>
   mutate(mean = case_when(is.na(mean) & Level6 %in% c("Chronic kidney disease, stage 1", "Chronic kidney disease, stage 2") ~ 0.052,
                           is.na(mean) & Level6 %in% c("Chronic kidney disease, stage 3b", "Chronic kidney disease, stage 3a") ~ 0.052,
                           is.na(mean)& is.na(Level6)& Level5=="Chronic kidney disease"~0.052,
                           is.na(mean)& Level6%in%c("Chronic kidney disease, stage unspecified")~0.052,
                           
                           TRUE ~ mean),
          county=case_when(county=="Muranga"~"Murang'a",TRUE~county))
 
 dim(ckd_matched)   # should now be 13062 x (ncol(ckd)+ncol(dw)+1) approximate
table(ckd_matched$county)

if (interactive()) ckd_matched|> dplyr::select(Level6,secondary_causes, sequela_name,mean)|>View()
 


 
 ## Analysis
ckd_stage_summary<- ckd_matched|>
   mutate(number=1)|>
   group_by(
     county,
     Year, 
     gender,
     keph_level_name,
     `Age years categorical`,
     `M&MCCoD  Reporting Mode`,
     Level6
   )|>
   summarise(cases=sum(number),
             dw=mean(mean,na.rm=T))|>
   ungroup()|>
  mutate(`M&MCCoD  Reporting Mode`=case_when(`M&MCCoD  Reporting Mode`%in%c("Mortality",  "Bid", "Unknown")~"Mortality", TRUE~`M&MCCoD  Reporting Mode`),
  )

# fwrite(ckd_stage_summary,"ckd stage.xlsx")
sum(is.na(ckd_stage_summary$gender))
table(ckd_stage_summary$county)
sum(is.na(ckd_stage_summary$`Age years categorical`))

## Method 1 for adjusting under-reporting by facility weight. ========================================

mt1_est<-ckd_stage_summary|>
  left_join(
    weightings|>
      dplyr::select(county,
                    `Keph level`,
                    weights_by_facility),
    # filter(!is.na(weights_by_facility)), 
    by=c("county","keph_level_name"="Keph level")
  )|>
  mutate(
    facility_weights=case_when(is.na(weights_by_facility)~1,TRUE~weights_by_facility),
    
    cases_weighted=round(cases/weights_by_facility,0))|>
  group_by(county,gender, `Age years categorical`, Year,`M&MCCoD  Reporting Mode`, Level6)|>
  
  
  summarise(
    cases_total=sum(cases,na.rm = T),
    estimated_cases_total=sum( cases_weighted, na.rm = T),
    dw=mean(dw)
    
  )|>
  left_join(population|>
              group_by( county, year_le, age_group, sex)|>
              summarise(pop=sum(population))|>
              ungroup()|>
              mutate(county=case_when(county=="Elgeyo-\n Marakwet"~"Elgeyo Marakwet",TRUE~county)),
            
            by=c("county","Year"="year_le","Age years categorical"="age_group","gender"="sex")
            )

  table(mt1_est$`M&MCCoD  Reporting Mode`)

## Method 1 b adjusting by level 4 to 6 facilities that handle chronic kidney diseases ==================== 
  
 mt1a_est<- ckd_stage_summary|>
  
  left_join(
    weightings|>
      dplyr:: select(county,
                     `weights by_level_4_6`
                     )|>filter(!is.na(`weights by_level_4_6`)),
    
    by=c("county")
        )|>
    mutate(
      
      cases_weighted=round(cases/`weights by_level_4_6`,0))|>
    group_by(county,gender, `Age years categorical`, Year,`M&MCCoD  Reporting Mode`, Level6)|>
   
    
    summarise(
      cases_total=sum(cases,na.rm = T),
      estimated_cases_total=sum( cases_weighted, na.rm = T)
    )|>
    ungroup()|>
    left_join(population|>
                group_by( county, age_group, year_le, sex)|>
                summarise(pop=sum(population))|>
                ungroup()|>
                mutate(county=case_when(county=="Elgeyo-\n Marakwet"~"Elgeyo Marakwet",TRUE~county)),
              
              by=c("county","Year"="year_le", "gender"="sex","Age years categorical"="age_group"))|>
    rename(level4_level6_method=estimated_cases_total)
  
 ## Method 2 population catchment by facility 
  
  wighted_by_catchment1<-ckd_stage_summary|>
    left_join(
      weightings|>
        dplyr::select(county, `Keph level`, weight_by_catchment_pop)|>
        filter(!is.na( weight_by_catchment_pop)), 
      by=c("county","keph_level_name"="Keph level")
    )|>
    mutate(
      facility_weights=case_when(is.na(weight_by_catchment_pop)~1,TRUE~weight_by_catchment_pop),
      
      cases_weighted=round(cases/weight_by_catchment_pop,0)
      )|>
    group_by(county,gender, `Age years categorical`, Year,`M&MCCoD  Reporting Mode`, Level6)|>
    
    
    summarise(
      cases_total=sum(cases,na.rm = T),
      estimated_cases_total=sum( cases_weighted, na.rm = T)
    )|>
    left_join(population|>
                group_by( county, year_le,age_group, sex)|>
                summarise(pop=sum(population))|>
                ungroup()|>
                mutate(county=case_when(county=="Elgeyo-\n Marakwet"~"Elgeyo Marakwet",TRUE~county)),
              
              
              by=c("county","Year"="year_le","Age years categorical"="age_group", "gender"="sex"))
  

  ### Methods 3 bed capacity weighting
  
  
  wighted_by_facility3<-ckd_stage_summary|>
    
    left_join(
      weightings|>
        dplyr:: select(county, weght_by_bedcapacity)|>filter(!is.na(weght_by_bedcapacity)),
      
      by=c("county")
    )|>
    mutate(
      
      cases_weighted=round(cases/weght_by_bedcapacity,0))|>
    group_by(county,gender, `Age years categorical`, Year,`M&MCCoD  Reporting Mode`, Level6)|>
    
    
    summarise(
      cases_total=sum(cases,na.rm = T),
      estimated_cases_total=sum( cases_weighted, na.rm = T)
    )|>
    ungroup()|>
    left_join(population|>
                group_by( county, age_group, year_le, sex)|>
                summarise(pop=sum(population))|>
                ungroup()|>
                mutate(county=case_when(county=="Elgeyo-\n Marakwet"~"Elgeyo Marakwet",TRUE~county)),
              
              by=c("county","Year"="year_le", "gender"="sex","Age years categorical"="age_group"))
  
  
  
  ## Method5 MOH 718 reporting rate for inpatient 
  
  weighting_moh718_reporting<-ckd_stage_summary|>
    left_join(
      ## Reporting rate merging
      moh_718_rate,
      by=c("Year"="year",
           "county")
    )|>
    mutate(
      
      cases_weighted=round(cases/(rate1/100),0))|>
    group_by(county,gender, `Age years categorical`, Year,`M&MCCoD  Reporting Mode`, Level6)|>
    
    
    summarise(
      cases_total=sum(cases,na.rm = T),
      estimated_cases_total=sum( cases_weighted, na.rm = T))|>
    ungroup()|>
    left_join(population|>
                group_by( county, age_group, year_le, sex)|>
                summarise(pop=sum(population))|>
                ungroup()|>
                mutate(county=case_when(county=="Elgeyo-\n Marakwet"~"Elgeyo Marakwet",TRUE~county)),
              
              by=c("county","Year"="year_le", "gender"="sex","Age years categorical"="age_group"))|>
    rename(MOH_718_reporting_rate=estimated_cases_total)
  
  
  
  
  
  ## Combine the data into one 
  
  comb_data<-mt1_est|>
    left_join(
      wighted_by_catchment1|>
        dplyr::select(-cases_total, -pop)|>
        rename(mtd2=estimated_cases_total),
      
      by=c("county",  "gender", "Age years categorical", "Year" ,"M&MCCoD  Reporting Mode","Level6"))|>
    left_join(
      wighted_by_facility3|>
        dplyr::select(-cases_total, -pop)|>
        rename(mtd3=estimated_cases_total),
      
      by=c("county",  "gender", "Age years categorical" , "Year" ,"M&MCCoD  Reporting Mode","Level6"))|>
    left_join(
      mt1a_est|>
        dplyr::select(-cases_total, -pop),
      by=c("county","Year", "gender","Age years categorical","M&MCCoD  Reporting Mode","Level6")
    )|>
    left_join(
      weighting_moh718_reporting|>
        dplyr::select(-cases_total, -pop),
      by=c("county","Year", "gender","Age years categorical","M&MCCoD  Reporting Mode","Level6")
      
    )
 names( comb_data)
  ## Summary for cases by year
  comb_data|>group_by(Year)|>reframe(mn=sum(cases_total),mtd1=sum(estimated_cases_total),
                                     mtd2=sum(mtd2), md3=sum(mtd3),
                                     md4=sum(level4_level6_method),
                                     moh_718=sum(MOH_718_reporting_rate))
  
  
  ## Prevalence of the cases by the methods per 100,000 =====================================================
  comb_data1<-comb_data|>
    filter(`M&MCCoD  Reporting Mode`=="Morbidity")|>
    group_by(
      county,
      Year,
      gender,
      `Age years categorical`,
      Level6
    )|>
    
    summarise(case=sum(cases_total),
              method1_cases=sum(estimated_cases_total),
              method2_cases=sum(mtd2),
              method3_cases=sum(mtd3),
              method_1b=sum(level4_level6_method),
              prevalence_akd=round(case/sum(pop)*1e+05,3),
              prevalence_method1=round(method1_cases/sum(pop)*1e+05,3),
              prevalence_method2=round(method2_cases/sum(pop)*1e+05,3),
              prevalence_method3=round(method3_cases/sum(pop)*1e+05,3),
              prevalence_ak1_method_level4_6_fac=round(method_1b/sum(pop)*1e+05,3),
              prevalence_mtd_moh718=round(MOH_718_reporting_rate/sum(pop)*1e+05,3),
              dw=mean(dw)
    )|>
    ungroup()|>
    
    
    ## YLD computation using the prevalence and disability weight methods dw ==============================
  
  mutate(yld_akd=prevalence_akd*dw, ## Article is Joshua Solomon
         yld_mtd1=prevalence_method1*dw,
         yld_mtd1_b=prevalence_ak1_method_level4_6_fac*dw,
         yld_mtd2=prevalence_method2*dw,
         yld_mtd3=prevalence_method3*dw,
         yld_mtd5_moh718=prevalence_mtd_moh718*dw
         
         
  )
  
  if (interactive()) View(comb_data1)
  # |>
  #   group_by(county, Year)|>
  #   summarise(cases=sum(case),
  #             method1_cases=sum(method1_cases),
  #             method2_cases=sum(method2_cases),
  #             method3_cases=sum(method3_cases),
  #             prevalence_akd=sum(prevalence_akd),
  #             prevalence_method1=sum(prevalence_method1),
  #             prevalence_method2=sum(prevalence_method2),
  #             prevalence_method3=sum(prevalence_method3)
  #   )
  
  
  
  if (interactive()) View(comb_data1)

  ## Mortality data
  comb_data2<-comb_data|>
    filter(`M&MCCoD  Reporting Mode`=="Mortality")|>
    group_by(
      county,
      Year,
      gender,
      `Age years categorical`,
      Level6
    )|>
    summarise(deaths=sum(cases_total),
              method1_deaths=sum(estimated_cases_total),
              method2_deaths=sum(mtd2),
              method3_deaths=sum(mtd3),
              method_level4_6=sum(level4_level6_method),
              MOH_718_reporting_rate=sum(MOH_718_reporting_rate)
              
    )|>
    ungroup()|>
    left_join(
      population,
      by=c("county",
           "gender"="sex",
           "Age years categorical"="age_group",
           "Year"="year_le")
    )|>
    
    mutate(
      
      ## Unadjusted cases
      
      yll=deaths*life_expectancy,
      
      ## adjusted cases
      yll_method1=method1_deaths*life_expectancy,
      yll_method1b=method_level4_6*life_expectancy,
      yll_method2=method2_deaths*life_expectancy,
      yll_method3=method3_deaths* life_expectancy,
      yll_method5=MOH_718_reporting_rate*life_expectancy
      
    )
  
  if (interactive()) View(comb_data2)
  ## Combine the data set for
  ckd_df<-comb_data1|>
    left_join(
      comb_data2,
      by=c("county",
           "Year",
           "gender",
           "Age years categorical",
           "Level6")
    )|>
    ## Compute the DALYs
    mutate(
      DALYs_unadjusted=yll+yld_akd,
      DALYs_mtd1=yll_method1+yld_mtd1,
      DALYs_mtd1b= yll_method1b+yld_mtd1_b,
      DALYs_mtd2=yll_method2+ yld_mtd2,
      DALYs_mtd3=yll_method3+yld_mtd3,
      DALYs_mtd5=yll_method5+yld_mtd5_moh718
      
    )|>
    filter(Year!=2026)

 ## Chronic Kidney disease by stage 
  # fwrite(ckd_df, "chronic kidney disease bod.xlsx")  
  
  



# 
# ## KHFA DATA
# library(readr)
# library(dplyr)
# khfa_dataa <- read_csv("khfa_dataa.csv")
# khfa_dataa|>dplyr::select(county, facility, contains("bed"))|>View()
# renal_facilities<-khfa_dataa|>
#   filter(offer_renal_services==1)|>
# mutate( facility=str_to_title(facility),
#         kmfl=gsub("n_|n","",kmfl))|>
#   clean_names()|>
#   mutate(kmfl_code = case_when(
#     nchar(kmfl) >= 6 ~ substr(kmfl, 1, 5),  # takes first 5 characters
#     TRUE ~ kmfl
#   ))
#   
# 
# fwrite(renal_facilities,"renal_services_khfa.csv")
# dim(renal_facilities)
# View(renal_facilities)
# 
# renal_facilities|>filter(
#   kmfl_code%in%aki_ckd$`Organisation unit code`
# )|>View()
# renal_facilities|>
#   count(keph_level)|>View()
# 
# setdiff(renal_facilities$kmfl_code,aki_ckd$`Organisation unit code`)
# 
# 
# data_dfs<-vroom("../Burden-of-disease-estimation/merged_gbd_data.csv")
# 
# data_dfs|>filter(grepl('kidney|glom',cause_name))|>View()
# 
# 
# # data[,grep("death|onset",names(data))]|>filter(!is.na(`M&MCCoD Report disease or condition directly leading to death on line a (Cause of death)`))|>View()
# # 
# # data|>
# #   filter(
# #   data$`M&MCCoD  Reporting Mode`!="Morbidity"
# #   )|>
# #  filter(
# #    grepl("gb60",`M&MCCoD Report disease or condition directly leading to death on line a (Code)`, ignore.case = T)
# #      
# #  )|>
# #   filter(!is.na(`M&MCCoD State the underlying causes Cause of death (ICD-11 Code)`))|>
# #     View()
# mortality_df<-data|>dplyr::select(contains("death")|contains("onset"))|>filter(!if_all(2:33,is.na))
# fwrite(mortality_df,"data_mortalities .csv")
# 
# comb_data|>
#   group_by(Year)|>
#   summarise(nn=sum(pop, na.rm = T))

  
  