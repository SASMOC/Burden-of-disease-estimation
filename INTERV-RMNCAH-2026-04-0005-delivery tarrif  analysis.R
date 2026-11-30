
## Get the distribution by levels
gc()

# Load required libraries
required_packages <- c(
  "tidyverse", "openxlsx", "lubridate", "janitor", 
  "scales", "knitr", "kableExtra", "ggplot2", "patchwork",
  "stringr", "here"
)

for (pkg in required_packages) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg, dependencies = TRUE)
    library(pkg, character.only = TRUE)
  }
}

# Set options
options(
  scipen = 999,
  digits = 4,
  stringsAsFactors = FALSE,
  width = 120
)

# -----------------------------------------------------------------------------
# 1. SOURCE MASTER CLEANING PIPELINE
# -----------------------------------------------------------------------------

source("master_cleaning.R")
source("master_aki_ckd.R")

# -----------------------------------------------------------------------------
# 2. DISEASE-SPECIFIC CONSTANTS
# -----------------------------------------------------------------------------
# Create standardized dataframe
df_dfs <- dfs_df %>%
  mutate(
    number = 1,
    `Organisation unit code` = as.character(`Organisation unit code`),
    `M&MCCoD  Reporting Mode` = case_when(
      `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown") ~ "Mortality",
      TRUE ~ `M&MCCoD  Reporting Mode`
    )
  ) %>%
  left_join(
    facilities_df %>%
      mutate(keph_level_name = case_when(
        code == 13939 ~ "Level 6",
        TRUE ~ keph_level_name
      )),
    by = c("Organisation unit code" = "code")
  ) %>%
  mutate(
    `Age years categorical` = fix_age_groups(`Age years categorical`),
    county = fix_county_names(county)
  )

## Delivery tarrif process
  df_delivery<-df_dfs|>
    filter(
      Level3=="Delivery"|  grepl("ja43|ja24|ja25|jb40",Final_Code, ignore.case = TRUE
      
      )
    )
dim(df_delivery)
  

names(df_delivery)

## Analysis to take consideration group by year, mode of delivery, 
  
  
  year_mode_delivery<-df_delivery|>
    filter(Level3=="Delivery")|>
   
   count(
      Year
      ,Level4)|>
    ungroup()|>
    mutate(
      proportion=n/sum(n),
      .by=Year
    )|>
    mutate(
      percentage_prop=round(proportion*100,2)
    )

  
  
  
  p1 <- year_mode_delivery %>%
    ggplot(aes(x = Year, y = n, fill = Level4)) +
    geom_col(position = "dodge") +
    geom_text(aes(label = comma(n)), 
              position = position_dodge(width = 0.9), 
              vjust = -0.3, size = 3) +
    scale_y_continuous(labels = comma) +
    labs(
      title = "Delivery Mode Counts by Year",
      x = "Year", y = "Number of Deliveries",
      fill = "Mode of Delivery"
    ) +
    theme_minimal()
  
  print(p1)
  
  
  avg_props <- year_mode_delivery %>%
    group_by(Level4) %>%
    summarise(avg_prop = mean(proportion, na.rm = TRUE))
  
  p2 <- year_mode_delivery %>%
    ggplot(aes(x = Year, y = proportion, fill = Level4)) +
    geom_col(position = "fill") +
    scale_y_continuous(labels = percent) +
    geom_text(aes(label = percent(proportion, accuracy = 0.1)), 
              position = position_fill(vjust = 0.5), size = 3) +
    labs(
      title = "Proportion of Delivery Modes Over Time",
      x = "Year", y = "Proportion",
      fill = "Mode of Delivery"
    ) +
    theme_minimal()
  
  print(p2)
  # Calculate averages
  avg_data <- year_mode_delivery %>%
    group_by(Level4) %>%
    summarise(proportion = mean(proportion, na.rm = TRUE)) %>%
    mutate(Year = "Average") # Add a new 'Year' category
  
  # Combine yearly data with average data
  combined_data <- bind_rows(
    year_mode_delivery %>% mutate(Year = as.character(Year)),
    avg_data
  )
  
  # 1. Compute overall average proportions per mode (across all years)
  avg_props <- year_mode_delivery %>%
    group_by(Level4) %>%
    summarise(proportion = mean(proportion, na.rm = TRUE)) %>%
    mutate(Year = "Average")   # new category
  
  # 2. Combine yearly data with the average row
  combined_data <- bind_rows(
    year_mode_delivery %>% mutate(Year = as.character(Year)),
    avg_props
  )
  
  # 3. Define the order of bars (put "Average" last)
  combined_data$Year <- factor(combined_data$Year, 
                               levels = c("2022", "2023", "2024", "2025", "Average"))
  
  # 4. Plot stacked bar chart
  p_stacked <- combined_data %>%
    ggplot(aes(x = Year, y = proportion, fill = Level4)) +
    geom_col(position = "stack") +
    geom_text(
      aes(label = percent(proportion, accuracy = 0.1)),
      position = position_stack(vjust = 0.5),
      size = 3
    ) +
    scale_y_continuous(labels = percent) +
    labs(
      title = "Proportion of Delivery Modes by Year",
      subtitle = "The last bar ('Average') shows the overall composition (2022–2025)",
      x = NULL,
      y = "Proportion",
      fill = "Mode of Delivery"
    ) +
    theme_minimal() +
    theme(legend.position = "bottom")
  
  print(p_stacked)
  
  
  ### Ceaserian sections data choice
  del_cs_by_choice<-df_delivery|>
    
    filter(Level4%in%c(
      "Single delivery by caesarean section"
    ))|>
    count(
      Year
      ,Level5)|>
    ungroup()|>
    pivot_wider(
      names_from = Year,
      values_from = n
    ) |>
    ungroup()
  ## How many complication were from the delivery
  df_delivery|>
    
    filter(
      Level3=="Delivery"|
      grepl("ja43|ja24|ja25|jb40",Final_Code, ignore.case = TRUE) &
            between(Year,2022,2025))|>
    count(
      Year
      ,Level3)|>
    ungroup()|>
    mutate(
      prop=round(n/sum(n)*100,2),
      .by=Year
    )|>
    ungroup()
   
  
  
  
  
## Delivery at keph level by year 

delivery_data<-df_delivery|>
    filter(between(Year,2022,2025))|>
   dplyr:: count(
      Year,
      keph_level_name
      # Level4
    )|>
    ungroup()|>
  mutate(
    prop=round(n/sum(n),4),
    .by=Year
  )|>
  ungroup()|>
  na.omit()

## Total deliveries in level 4-6 on average
n_distinct(df_delivery$official_name)
## Number of facilities by KEPH level 
n_facilities<-df_delivery|>
  distinct(keph_level_name,official_name)|>
  count(keph_level_name)|>ungroup()

total_keph_level <- tribble(
  ~keph_level_name, ~number_fac,
  "KEPH Level 2", 11065,
  "KEPH Level 3", 2691,
  "KEPH Level 4", 985,
  "KEPH Level 5", 40,
  "KEPH Level 6",6
)



## KHIS aggregate data 
khis_del_keph2_6<-readxl::read_excel("../Burden-of-disease-estimation/Deliveries by KEPH level.xls")|>
  clean_names()|>
  filter(
    between(periodname,2022,2026)
  )|>
  dplyr::select(
    periodname,
    organisationunitname_3,
    total_deliveries
  )|>
  mutate(
    prop=round(total_deliveries/sum(total_deliveries),4),
    .by=periodname
  )|>
  ungroup()
View(khis_del_keph2_6)
  

## The estimated total deliveries in each from 2026 through 2025

deli_2022_2026<-readr::read_csv("Outputs/skilled deliveries.csv")

## NOTE (2026-08-15): use Total Skilled Deliveries only - do not add Skilled
## Deliveries Missed Opportunities on top of it.
khis_agg <- deli_2022_2026|>
  group_by(Year)|>
  mutate(
    cases_khis=`Total Skilled Deliveries`
  )|>
  ungroup()|>
  distinct(Year,
           cases_khis,.keep_all = TRUE)|>
  
  
  filter(between(Year,2022,2025))|>
  group_by(Year)|>
  reframe(
    total_year=sum(cases_khis)
  )
# ## get the proportion of cs to the total, normal to total deliveries, assisted to overall, and spontaneous to overall
# mutate(
#   prop_cs_to_total=`MOH 711 Caesarian Sections`/`Total deliveries`,
#   prop_assisted_to_total=`MOH 711 Assisted vaginal delivery`/`Total deliveries`,
#   normal_to_total=`MOH 711 Normal Deliveries`/`Total deliveries`
# )|>
# ## get the overall mean of the proportion
# mutate(
#   mean_prop_cs_to_total=mean(prop_cs_to_total, na.rm = TRUE),
#   mean_prop_assisted_to_total=mean(prop_assisted_to_total, na.rm = TRUE),
#   mean_normal_to_total=mean(normal_to_total, na.rm = TRUE),
#   
#   total =sum(cases_khis)
# )|>
# ungroup()

khis_tracker_deliveries_by_level<-khis_del_keph2_6|>
  filter(between(periodname,2022,2025))|>
  mutate(periodname=as.numeric(periodname))|>
  left_join(khis_agg,by=c("periodname"="Year"))|>
  left_join(total_keph_level,by=c("organisationunitname_3"="keph_level_name"))|>
  mutate(
    estimated_deliveries=round(total_year*prop,0)
  )|>
  mutate(
    
    ## Number of deliveries from each health facility excluding spinal in level 6
    estimated_average_deliveries=round(estimated_deliveries/number_fac,0)
  )|>
 rename(Health_facility_delivery=total_deliveries)

  fwrite(khis_tracker_deliveries_by_level,"level 2 to level 6 deliveries by year.csv")
##Visualization of it
  
  