# =============================================================================
# 03_clean_data.R — Core M&M data cleaning function
# =============================================================================
# Performs: date parsing, age categorisation, gender harmonisation,
#           cause-of-death imputation, ICD-11 code cleaning, ICD-11 join.
# =============================================================================

clean_mortality_data <- function(df, icd_11_ref) {
  
  cat("[03_clean] Starting clean_mortality_data()...\n")
  
  # ---- Helper: robust datetime parser --------------------------------------
  parse_dt <- function(x) {
    x |>
      stringr::str_remove_all("[zZ]") |>
      stringr::str_replace_all("[tT]", " ") |>
      lubridate::parse_date_time(
        orders = c("ymd HMS", "ymd HM", "dmy HMp", "dmy HM", "dmy")
      ) |>
      lubridate::with_tz("Africa/Nairobi")
  }
  
  # ---- Helper: convert time-interval units to days -------------------------
  to_days <- function(value, unit) {
    case_when(
      unit %in% c("weeks","week","Week","Weeks")            ~ value * 7,
      unit %in% c("months","month","Month","Months")        ~ value * 30.25,
      unit %in% c("year","Years","Year")                    ~ value * 365.25,
      unit %in% c("Hour","Hours","hour")                    ~ value / 24,
      unit %in% c("minutes","Minutes","minute","Minute")    ~ value / (60 * 24),
      TRUE                                                  ~ value
    )
  }
  
  df <- df |>
    dplyr::select(-any_of(c("Program stage", "Geometry",
                            "Longitude", "Latitude", "Organisation unit"))) |>
    mutate(across(where(is.character), str_to_title)) |>
    
    # --- Parse all datetime columns -----------------------------------------
  mutate(
    `M&MCCoD  Date and time of Death`        = parse_dt(`M&MCCoD  Date and time of Death`),
    `M&MCCoD Demographic Date of Admission`  = parse_dt(`M&MCCoD Demographic Date of Admission`),
    `M&MCCoD_Alive_Date of Admission`        = parse_dt(`M&MCCoD_Alive_Date of Admission`),
    `M&MCCoD_Alive_Date of Discharge`        = parse_dt(`M&MCCoD_Alive_Date of Discharge`),
    `Event date`                             = with_tz(`Event date`, tzone = "Africa/Nairobi")
  ) |>
    
    # --- Duration of stay ---------------------------------------------------
  mutate(
    duration_stay_in_hospital = case_when(
      `M&MCCoD  Reporting Mode` == "Morbidity" ~
        as.numeric(difftime(`M&MCCoD_Alive_Date of Discharge`,
                            `M&MCCoD_Alive_Date of Admission`, units = "days")),
      TRUE ~
        as.numeric(difftime(`M&MCCoD  Date and time of Death`,
                            `M&MCCoD_Alive_Date of Admission`, units = "days"))
    ),
    hours_of_stay = case_when(
      `M&MCCoD  Reporting Mode` == "Morbidity" ~
        as.numeric(difftime(`M&MCCoD_Alive_Date of Discharge`,
                            `M&MCCoD_Alive_Date of Admission`, units = "hours")),
      TRUE ~
        as.numeric(difftime(`M&MCCoD  Date and time of Death`,
                            `M&MCCoD_Alive_Date of Admission`, units = "hours"))
    ),
    
    # Time-interval durations a, b, c
    duration_a = to_days(
      `MCCOD Report disease or condition directly leading to death on line a (Time interval from onset to death)`,
      `M&MCCoD Report disease or condition directly leading to death on line a (Time interval type from onset to death)`
    ),
    duration_b = to_days(
      `M&MCCoD Report chain of events 'due to' (b) in order (Time interval from onset to death)`,
      `MCCOD Report chain of events 'due to' (b) in order (Time interval type from onset to death)`
    ),
    duration_c = to_days(
      `M&MCCoD Report chain of events 'due to' (c) in order (if applicable) (Time interval from onset to death)`,
      `M&MCCoD Report chain of events 'due to' (c) in order (if applicable) (Time interval type from onset to death)`
    ),
    duration_days=case_when(
      is.na(duration_a)~coalesce(  duration_b,duration_c,duration_stay_in_hospital),TRUE~duration_a
    ),
    duration_year=duration_days/365.25
  ) |>
    
    # --- Event date harmonisation ------------------------------------------
  mutate(
    `Event date` = as.POSIXct(`Event date`, format = "%Y-%m-%d %H:%M:%S",
                              tz = "Africa/Nairobi")
  ) |>
    
    # --- Gender harmonisation ----------------------------------------------
  rename(gender = `M&MCCoD Sex`) |>
    mutate(
      gender   = str_squish(str_to_lower(gender)),
      gender   = case_when(
        gender == "m"                              ~ "male",
        gender == "f"                              ~ "female",
        gender %in% c("unisex","intersex","sex")   ~ "intersex",
        TRUE                                        ~ gender
      ),
      DateTime = as.POSIXct(`M&MCCoD  Date and time of Death`,
                            format = "%Y-%m-%d %H:%M:%S", tz = "Africa/Nairobi"),
      DateTime = if_else(is.na(DateTime), `Event date`, DateTime),
      Year     = year(DateTime),
      Month    = format(DateTime, "%b")
    ) |>
    
    # --- Age in years + categorical ----------------------------------------
  mutate(
    `Age years` = case_when(
      `M&MCCoD_Alive_Age Unit` == "Years"  ~ `M&MCCoD Age`,
      `M&MCCoD_Alive_Age Unit` == "Months" ~ `M&MCCoD Age` / 12,
      `M&MCCoD_Alive_Age Unit` == "Days"   ~ `M&MCCoD Age` / 365,
      TRUE                                  ~ `M&MCCoD Age`
    ),
    `Age years`             = round(`Age years`, 1),
    `Age years categorical` = cut(
      `Age years`,
      breaks = c(0, 1, 3, 5, 10, 15, 20, 25, 30, 35, 40, 45, 50, 55,
                 60, 65, 70, 75, 80, 85, 90, 95, Inf),
      labels = c("<1","1-2","3-4","5-9","10-14","15-19","20-24","25-29",
                 "30-34","35-39","40-44","45-49","50-54","55-59",
                 "60-64","65-69","70-74","75-79","80-84","85-89","90-94","95+"),
      right = FALSE, include.lowest = TRUE
    ),
    `Age years categorical` = factor(`Age years categorical`, ordered = TRUE),
    age_category1=case_when(
      `Age years`<=12~"12 years and below (Child)",
      TRUE~ "Above 12 years (Adults)"
    ),
    age_category2=case_when(
      `Age years`<18~"Below 18 years",
      TRUE~ "Above 18 years"
    )
  ) |>
    
    # --- Underlying cause-of-death fallback chain --------------------------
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
          `M&MCCoD Report chain of events 'due to' (b) in order (Cause of death (free text))`
        ),
      TRUE ~ `M&MCCoD State the underlying causes (Cause of death)`
    )
  ) |>
    
    # --- Count of causes per record ----------------------------------------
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
  ) |>
    
    # --- Reporting mode standardisation ------------------------------------
  mutate(
    `M&MCCoD  Reporting Mode` = case_when(
      `M&MCCoD  Reporting Mode` == "Mortality-Option" ~ "Mortality",
      `M&MCCoD  Reporting Mode` == "" &
        !is.na(`M&MCCoD Report disease or condition directly leading to death on line a (Cause of death)`)
      ~ "Mortality",
      `M&MCCoD  Reporting Mode` == "" &
        !is.na(`M&MCCoD_Alive_Primary diagnosis (Code)`)
      ~ "Morbidity",
      TRUE ~ `M&MCCoD  Reporting Mode`
    )
  ) |>
    
    # --- ICD code derivation ------------------------------------------------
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
        paste(str_extract(Code, "^[^&]+"),
              str_extract(Code, "\\(([^)]+)\\)", group = 1)),
      str_detect(Code, "&") ~ str_extract(Code, "^[^&]+"),
      str_detect(Code, "/") & str_detect(Code, "\\(") ~
        paste(str_extract(Code, "^[^/]+"),
              str_extract(Code, "\\(([^)]+)\\)", group = 1)),
      str_detect(Code, "/")  ~ str_extract(Code, "^[^/]+"),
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
  ) |>
    
    # --- Special cases & abbreviations -------------------------------------
  mutate(
    Final_Code = case_when(
      `M&MCCoD Report disease or condition directly leading to death on line a (Cause of death)` == "D36.7"
      ~ "D36.7",
      TRUE ~ Final_Code
    ),
    `M&MCCoD Report disease or condition directly leading to death on line a (Cause of death)` = case_when(
      `M&MCCoD Report disease or condition directly leading to death on line a (Cause of death)` == "Ge"                                 ~ "Gastro Enteritis",
      `M&MCCoD Report disease or condition directly leading to death on line a (Cause of death)` %in% c("DKA","Dka")                    ~ "Diabetic Keto-Acidosis",
      `M&MCCoD Report disease or condition directly leading to death on line a (Cause of death)` == "Ptb"                                ~ "Pulmonary Tuberculosis",
      `M&MCCoD Report disease or condition directly leading to death on line a (Cause of death)` == "Rvd"                                ~ "Respiratory Viral Disease",
      `M&MCCoD Report disease or condition directly leading to death on line a (Cause of death)` == "Cva"                                ~ "Cerebrovascular Accident",
      `M&MCCoD Report disease or condition directly leading to death on line a (Cause of death)` == "Delivery By Elective Caesarean Section" ~ "Delivery By Emergency Caesarean Section",
      `M&MCCoD Report disease or condition directly leading to death on line a (Cause of death)` == "Ccf"                                ~ "Congestive Cardiac Failure",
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
      `M&MCCoD Report disease or condition directly leading to death on line a (Cause of death)` == "D36.7"     ~ "D36.7",
      TRUE ~ `M&MCCoD State the underlying causes Cause of death (ICD-11 Code)`
    ),
    Final_Code = str_replace(Final_Code, "[/,\\\\\\s].*$", ""),
    Final_Code = str_trim(Final_Code),
    Final_Code = str_to_lower(Final_Code)
  ) |>
    left_join(icd_11_ref, by = c("Final_Code" = "Code"))
  
  cat("[03_clean] Cleaning complete. Rows:", nrow(df), "\n")
  return(df)
}

# --- Population preparation (split 0-4 into 0-1 and 1-4) --------------------
prepare_population <- function(proj_pop, census_age_0_4) {
  
  split_props <- census_age_0_4 |>
    filter(SubCounty == "ALL", Age %in% c(0, "0 - 4")) |>
    dplyr::select(-Total, -SubCounty) |>
    pivot_longer(cols = -c(County, Age),
                 names_to = "gender", values_to = "total") |>
    pivot_wider(names_from = Age, values_from = total) |>
    mutate(
      props_0_1 = `0` / `0 - 4`,
      props_1_4 = 1 - props_0_1,
      County    = str_to_title(gsub("/", " ", County))
    ) |>
    dplyr::select(County, gender, props_0_1, props_1_4)
  
  split_0_4 <- proj_pop |>
    filter(Age == "0-4") |>
    mutate(county = fix_county_names(county)) |>
    left_join(split_props, by = c("county" = "County", "gender")) |>
    filter(!is.na(props_0_1)) |>
    rowwise() |>
    mutate(
      value_0   = population * props_0_1,
      value_1_4 = population * props_1_4
    ) |>
    ungroup() |>
    dplyr::select(-population, -props_0_1, -props_1_4, -Age) |>
    pivot_longer(cols = c(value_0, value_1_4),
                 names_to = "Age", values_to = "population") |>
    mutate(Age = ifelse(Age == "value_0", "0 - 1", "1-4"))
  
  age_levels <- c("0 - 1","1-4","5-9","10-14","15-19","20-24",
                  "25-29","30-34","35-39","40-44","45-49",
                  "50-54","55-59","60-64","65-69","70-74","75-79","80+")
  
  bind_rows(split_0_4, proj_pop |> filter(Age != "0-4", gender != "Total")) |>
    mutate(
      gender = tolower(gender),
      Age    = factor(Age, levels = age_levels, ordered = TRUE),
      county = fix_county_names(county)
    ) |>
    group_by(year) |>
    mutate(weights = population / sum(population, na.rm = TRUE)) |>
    ungroup()
}

message("[03_clean_data.R] Cleaning functions loaded.")

