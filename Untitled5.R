## ============================================
## ==============Application of the adjusting factors to the   Morbidity and mortality data==========
##============================================

library(pacman)
p_load(ggplot2, reshape2, tidyr, dplyr, readr, data.table, readxl, sf, scales, RColorBrewer, tibble)



## CEMA color scheme for visualization
my_colors <- c(
  "#FE7501", "#27AAE1", "#76b5c5", "#063970",
  "#141", "#eab676","#FF5733", "#C70039", "#900C3F", "#581845"
)
## ========= Load the tracker data =======================
khis_data  <- readRDS("data_clean6a.rds")

population <- readRDS("population data.rds")
# =============Life expectancy ================
lf_table <- fread("Projected life expectancy.csv") |>
# lf_table<-readRDS("life expectancy table.rds")|>
  # dplyr::select(-V1) |>
  mutate(
    county = case_when(
      county == "Elgeyo-Marakwet" ~ "Elgeyo Marakwet",
      county == "Tharaka-Nithi"   ~ "Tharaka Nithi",
      TRUE ~ county
    ),
    age_group = case_when(
      age_group == "1 - 5"  ~ "1-4",
      age_group == "5 - 10" ~ "5-9",
      age_group == "10 - 15" ~ "10-14",
      age_group == "15 - 20" ~ "15-19",
      age_group == "20 - 25" ~ "20-24",
      age_group == "25 - 30" ~ "25-29",
      age_group == "30 - 35" ~ "30-34",
      age_group == "35 - 40" ~ "35-39",
      age_group == "40 - 45" ~ "40-44",
      age_group == "45 - 50" ~ "45-49",
      age_group == "50 - 55" ~ "50-54",
      age_group == "55 - 60" ~ "55-59",
      age_group == "60 - 65" ~ "60-64",
      age_group == "65 - 70" ~ "65-69",
      age_group == "70 - 75" ~ "70-74",
      age_group == "75 - 80" ~ "75-79",
      age_group %in% c("80 - 85","85 - 90","90 - 95","95 -100") ~ "80+",
      TRUE ~ age_group
    ),
    age_group = factor(age_group, ordered = TRUE),
    year_le = as.character(year_le)
  )

# ── Clean population data ─────────────────────────────────────
pop_data <- population |>
  rename(
    County     = county,
    Year       = year,
    Gender     = gender,
    AgeGroup   = Age,
    Population = population
  ) |>
  mutate(Year = as.numeric(Year))

## Ordered age category
age_levels <- c(
  "0 - 1", "1-4", "5-9", "10-14", "15-19", "20-24", "25-29", "30-34",
  "35-39", "40-44", "45-49", "50-54", "55-59", "60-64","65+", "65-69",
  "70-74","75+", "75-79", "80+","81-84","85-89","90-94","95+"
)


# ── Clean KHIS data ───────────────────────────────────────────
khis_data1 <- khis_data |>
  rename(
    County        = county,
    Gender        = gender,
    AgeGroup      = `Age years categorical`,
    Disease       = Level4
  ) |>
  separate(`Keph level`, into = c("levels","FacilityLevel", sep=" "))|>
  mutate(AgeGroup=case_when(AgeGroup=="<1"~"0 - 1",
                            AgeGroup%in%c("1-2","3-4")~"1-4",
                            TRUE~AgeGroup))|>
  
  mutate(AgeGroup=factor(AgeGroup,levels =age_levels, ordered = TRUE ))


## recode the age category into 80+, 0-1 and 1-4 to merge the knbs projections
khis_data1a<-khis_data1|>  
  
  mutate(
    AgeGroup = case_when(
      AgeGroup == "<1"                              ~ "0 - 1",
      AgeGroup %in% c("1-2", "3-4")                ~ "1-4",
      AgeGroup %in% c("80-84","85-89","90-94","95+") ~ "80+",
      TRUE                                          ~ AgeGroup
    ),
    # ✅ FacilityLevel as ordered factor — preserves clinical hierarchy
    FacilityLevel = factor(FacilityLevel,
                           levels = c("2","3","4","5","6"),
                           ordered = FALSE)
  )
print(dim(khis_data1a))
# ── Aggregate to county × year × disease × age × gender  and filter out the deliveries cases in hospitals───────
khis_data2 <- khis_data1a |>
  filter(
    !is.na(County),
    County != "Nan",
    !is.na(Disease),
    !is.na(`M&MCCoD  Reporting Mode`),
    !Final_Code %in% c(
      "jb20.0","jb20.z","jb20.1","jb20",
      "jb22.0","jb22.1","jb22.z"
    )
  ) |>
  mutate(
    `M&MCCoD  Reporting Mode` = case_when(
      `M&MCCoD  Reporting Mode` == "Bid" ~ "Mortality",
      TRUE ~ `M&MCCoD  Reporting Mode`
    )
  )
print(dim(khis_data2))


## Get the summary at level 1



plot_data <- khis_data2 |>
  filter(Year > 2021) |>
  mutate(Level1 = trimws(Level1)) |>
  mutate(Level1=as.factor(Level1))|>
  filter(Level1 != "X Extension Codes") |>
  group_by(Year, Level1, `M&MCCoD  Reporting Mode`) |>
  summarise(cases = sum(number, na.rm = TRUE), .groups = "drop") |>
  ungroup() |>
  rename(Type=`M&MCCoD  Reporting Mode`)

# Level 1 plot
top_causes <- plot_data |>
  group_by(Level1) |>
  summarise(total = sum(cases)) |>
  pull(Level1)

plot_data_top <- plot_data |> filter(Level1 %in% top_causes& Level1!=" X Extension Codes" )|>
  mutate(Level1=factor(Level1, levels = c( "Non-communicable"  ,"Communicable,Maternal, Child, Nutrition", "Injury" ), ordered = T))|>na.omit()
## Bar graph and line graph
plot1 <- ggplot(plot_data_top|>filter(Year<2026), aes(x = as.numeric(as.character(Year)))) +
  # Bars (using fill)
  geom_col(
    aes(y = cases, fill = Level1),
    position = position_dodge(width = 0.9),
    width = 0.8
  ) +
  # Lines and points (using color)
  geom_line(
    aes(y = cases, color = Level1, group = Level1),
    position = position_dodge(width = 0.9),
    size = 1
  ) +
  geom_point(
    aes(y = cases, color = Level1, group = Level1),
    position = position_dodge(width = 0.9),
    size = 2
  ) +
  scale_y_continuous(labels = scales::comma) +
  facet_wrap(~ Type, scales = "free_y", ncol = 2) +
  theme_minimal(base_size = 16) +
  theme(
    legend.position = "bottom",
    legend.title = element_blank(),
    axis.text.x = element_text(size = 16),
    axis.text.y = element_text(size = 16),
    strip.text = element_text(face = "bold", size = 16),
    panel.grid.major.x = element_blank(),
    legend.text = element_text(size = 16),
    axis.title.x = element_text(size = 16),
    axis.title.y = element_text(size = 16)
  ) +
  labs(
    y = "Reported cases",
    x = "Year",
    caption = "Data: KHIS | Excludes extension codes"
  ) +
  # Use the same color palette for both fill and color
  scale_fill_manual(values = my_colors) +
  scale_color_manual(values = my_colors)

ggsave(plot = plot1,
       filename = "plots/Level1_combined.png",
       dpi = 300,
       width = 12,
       height = 10)


## Get the mortalities by age group and gender and extract the top 20 cause of morbidity and mortality

# ---- 1. Define top N per Level1 ----
top_n <- list(
  "Communicable, Maternal, Child, Nutrition" = 8,
  "Non-communicable" = 12,
  "Injury" = 3
)

# ---- 2. Aggregate and standardize Level1 ----
top_causes_data <- khis_data2 %>%
  filter(Year > 2021 & Year < 2026) %>%
  mutate(
    Level1_std = case_when(
      grepl("Maternal, Child, Nutrition", Level1, ignore.case = TRUE) ~ "Communicable, Maternal, Child, Nutrition",
      grepl("Non-communicable", Level1, ignore.case = TRUE) ~ "Non-communicable",
      grepl("Injury", Level1, ignore.case = TRUE) ~ "Injury",
      
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(Level1_std)) %>%
  group_by(Year, Level1_std, Disease, AgeGroup, Gender) %>%
  summarise(total = sum(number), .groups = "drop")


top_causes_data <- top_causes_data %>%
  mutate(
    AgeGroup = factor(AgeGroup,
                      levels = age_levels,
                      ordered = TRUE)
  )
# ── 0. Define top-N per group ───────────────────────────────────────────────
top_n <- list(
  "Communicable, Maternal, Child, Nutrition" = 12,
  "Non-communicable"                         = 8,
  "Injury"                                   = 3
)

n_cmnn <- top_n[["Communicable, Maternal, Child, Nutrition"]]
n_ncd  <- top_n[["Non-communicable"]]
n_inj  <- top_n[["Injury"]]

# ── 1. Rank by disease-level total within each group ────────────────────────
top_causes_data <- top_causes_data %>%
  group_by(Level1_std, Disease) %>%
  mutate(disease_total = sum(total, na.rm = TRUE)) %>%
  ungroup() %>%
  group_by(Level1_std) %>%
  mutate(rank = dense_rank(desc(disease_total))) %>%
  ungroup()

# ── 2. Create display labels ─────────────────────────────────────────────────
top_causes_data <- top_causes_data %>%
  mutate(
    cause_display = case_when(
      Level1_std == "Communicable, Maternal, Child, Nutrition" & rank <= n_cmnn
      ~ sprintf("%d. %s", rank, Disease),
      Level1_std == "Communicable, Maternal, Child, Nutrition"
      ~ "Other CMNN",
      
      Level1_std == "Non-communicable" & rank <= n_ncd
      ~ sprintf("%d. %s", rank, Disease),
      Level1_std == "Non-communicable"
      ~ "Other Non-communicable",
      
      Level1_std == "Injury" & rank <= n_inj
      ~ sprintf("%d. %s", rank, Disease),
      Level1_std == "Injury"
      ~ "Other Injury",
      
      TRUE ~ Disease
    )
  )

# ── 3. Build ordered factor levels ───────────────────────────────────────────
top_diseases <- top_causes_data %>%
  filter(
    (Level1_std == "Communicable, Maternal, Child, Nutrition" & rank <= n_cmnn) |
      (Level1_std == "Non-communicable"                         & rank <= n_ncd)  |
      (Level1_std == "Injury"                                   & rank <= n_inj)
  ) %>%
  distinct(Level1_std, rank, Disease) %>%
  mutate(label = sprintf("%d. %s", rank, Disease)) %>%
  arrange(Level1_std, rank)

cmnn_levels <- c(
  top_diseases %>% filter(Level1_std == "Communicable, Maternal, Child, Nutrition") %>% pull(label),
  "Other CMNN"
)
ncd_levels <- c(
  top_diseases %>% filter(Level1_std == "Non-communicable") %>% pull(label),
  "Other Non-communicable"
)
inj_levels <- c(
  top_diseases %>% filter(Level1_std == "Injury") %>% pull(label),
  "Other Injury"
)

all_levels <- c(cmnn_levels, ncd_levels, inj_levels)

top_causes_data <- top_causes_data %>%
  mutate(cause_display = factor(cause_display, levels = all_levels, ordered = FALSE))

# ── 4. Build colour palettes ─────────────────────────────────────────────────
cols_cmnn <- colorRampPalette(brewer.pal(9, "Reds"))(n_cmnn + 1)
cols_ncd  <- colorRampPalette(brewer.pal(9, "Blues"))(n_ncd  + 1)
cols_inj  <- colorRampPalette(brewer.pal(9, "Greens"))(n_inj + 1)

lvls <- levels(top_causes_data$cause_display)

color_map <- c(
  # CMNN top N
  setNames(cols_cmnn[1:n_cmnn],   lvls[1:n_cmnn]),
  # Other CMNN
  setNames(cols_cmnn[n_cmnn + 1], "Other CMNN"),
  
  # NCD top N
  setNames(cols_ncd[1:n_ncd],     lvls[(n_cmnn + 2):(n_cmnn + 1 + n_ncd)]),
  # Other NCD
  setNames(cols_ncd[n_ncd + 1],   "Other Non-communicable"),
  
  # Injury top N
  setNames(cols_inj[1:n_inj],     lvls[(n_cmnn + n_ncd + 3):(n_cmnn + n_ncd + 2 + n_inj)]),
  # Other Injury
  setNames(cols_inj[n_inj + 1],   "Other Injury")
)

# ── 5. Plot ──────────────────────────────────────────────────────────────────
p <- ggplot(
  top_causes_data %>% filter(Gender %in% c("male", "female"), 
                             !is.na(AgeGroup)),
  aes(x = AgeGroup, y = total, fill = cause_display)
) +
  geom_col(position = "stack", width = 0.85) +
  facet_grid(
    Gender ~ .,
    switch   = "y",
    labeller = labeller(Gender = c(female = "Female", male = "Male"))
  ) +
  scale_fill_manual(values = color_map, name = NULL) +
  scale_y_continuous(
    labels = scales::comma,
    expand = expansion(mult = c(0, 0.05))
  ) +
  labs(
    title    = "Burden of Disease by Age and Gender (2022–2025)",
    subtitle = "Top causes within CMNN, NCDs and Injuries – others grouped",
    y        = "Reported cases / deaths",
    x        = "Age group (Years)",
    caption  = "Data source: KHIS | Top causes; others aggregated per group"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position    = "right",
    legend.text        = element_text(size = 10, margin = margin(b = 2)),
    legend.key.height  = unit(0.9, "lines"),
    legend.key.width   = unit(0.6, "lines"),
    axis.text.x        = element_text(angle = 90, hjust = 1, vjust = 1, size = 10),
    axis.text.y        = element_text(size = 11),
    strip.text         = element_text(face = "bold", size = 14),
    strip.background   = element_rect(fill = "grey95"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor   = element_blank(),
    plot.title.position = "plot"
  ) +
  guides(fill = guide_legend(ncol = 1, reverse = FALSE))

print(p)

# Save
ggsave("plots/top_causes_age_gender_numbered_legend.png",
       plot = p, width = 16, height = 11, dpi = 320)



## Now we do summarises for cases and find the case fatality ratio within that age category in that county over that year
khis_data2a <- khis_data2 |>
  group_by(County, Year, AgeGroup, Gender, Disease,
           `M&MCCoD  Reporting Mode`, FacilityLevel) |>
  summarise(Cases = sum(number, na.rm = TRUE), .groups = "drop") |>
  pivot_wider(
    names_from  = `M&MCCoD  Reporting Mode`,
    values_from = Cases,
    values_fill = 0        # numeric, not '0'
  )|>
  rename(Deaths=Mortality,
         Cases=Morbidity)|>
  mutate(
    CFR = round(Deaths / (Cases + Deaths), 3),
    Source="KHIS_ind",
    Year=as.integer(Year),
    AgeGroup=factor(AgeGroup,
                    levels = c("0 - 1"  ,
                               "1-4"  ,
                               "5-9" ,
                               "10-14" ,
                               "15-19" ,
                               "20-24",
                               "25-29",
                               "30-34" ,
                               "35-39" ,
                               "40-44" ,
                               "45-49", 
                               "50-54",
                               "55-59" ,
                               "60-64",
                               "65-69" ,
                               "70-74" ,
                               "75-79",
                               "80+" ),
                    ordered = T)
  )


print(sum(khis_data2a$Deaths, na.rm = T))
print(sum(khis_data2a$Cases, na.rm=T))
# ── Join population ────────────────────────────────────────────

khis_df <- khis_data2a |>
  left_join(
    pop_data,
    by = c(
      "Year",
      "AgeGroup",
      "Gender",
      "County"
    )
  )
View(khis_df)

## Weighting factors by facility reported, probable population catchment and bed capacity

facility_weights <- read_excel("facility_weights.xlsx", sheet = 2)|>
separate(`Keph level`, into=c("level","FacilityLevel"),
         sep = " ")


## Merge the two data sets and compute the adjusted cases
df_merged_adj<-khis_df|>
  ## Join by keph level and county for probable catchment population and reporting rates by facilities
  left_join(facility_weights|>
              select(county,FacilityLevel, weights_by_facility,weight_by_catchment_pop),
            by=c("County"="county",
                 "FacilityLevel")
            )|>
  ## Left_join again by bed capacity and weights from level 4,5 and 6 facilities reporting rate
  left_join(facility_weights|>
              select(county,
                     weights_fac_4_6=`weights by_level_4_6`,
                     weght_by_bedcapacity)|>
              filter(!if_all(2:3, is.na)),
            by=c("County"="county")
  )|>
  mutate(
    weight_by_catchment_pop = ifelse(weight_by_catchment_pop == 0 | is.na(weight_by_catchment_pop), 
                                     NA_real_, weight_by_catchment_pop)
  )|>
  ## Estimate the probable cases by the four four factors
mutate(
  est1_fac=round(Cases/weights_by_facility,0),         ## To quantify 1/reporting  to get the multiplier (Cases*Multiplier factor) 
  est1_mort_fac=round(Deaths/weights_by_facility,0),
  est2_fac_lvl4_6=round(Cases/ weights_fac_4_6,0),## Reporting rate by county level 4 to level 6 overall for adjusting the cases
  est2_fac_deaths_lvl4_6=round(Deaths/ weights_fac_4_6,0),
  est3_bedcap=round(Cases/weght_by_bedcapacity,0),  ## Bed capacity adjustment factor
  est3_bedcap_deaths=round(Deaths/weght_by_bedcapacity,0),
  est4_pop_catchment=round(Cases/weight_by_catchment_pop,0), ## Scaling factor by population catchment 
  est4_pop_catchment_deaths=round(Deaths/weight_by_catchment_pop,0)
)
#### ===============================================================
## The estimated cases by county and year, age standardized and gender and disease

Summary_df<-df_merged_adj|>
  group_by(
    Year,
    County,
    AgeGroup,
    Gender,
    Disease
  )|>
  
  ## Get summarise for each of the methods and 
  summarise(
    Unadjusted_cases=sum(Cases, na.rm = T),
    undadjusted_deaths=sum(Deaths,na.rm = T),
    method1_adjusted_cases=sum(est1_fac, na.rm = T),## Adjusted by all facilities reported level 2 through level 6
    method1_adjusted_deaths=sum(est1_mort_fac, na.rm = T), 
    method2_adjusted_cases=sum(est2_fac_lvl4_6, na.rm = T),## Adjusted cases by level 4 to 6 reporting rates
    method2_adjusted_deaths=sum(est2_fac_deaths_lvl4_6, na.rm = T),
    method3_adjusted_cases=sum( est3_bedcap, na.rm = T), ## Bed capacity adjusting rate for facilities offering inpatient services
    method3_adjusted_deaths=sum( est3_bedcap_deaths, na.rm = T),
    method4_adjusted_cases=sum(est4_pop_catchment, na.rm = T),## Probable facility catchment population/area
    method4_adjusted_deaths=sum(est4_pop_catchment_deaths, na.rm = T)
  )|>
  ungroup()|>
  filter(Year>2018)
## Summary of cases by year

summary_dfs_year<-Summary_df |>
  group_by(Year) |>
  summarise(
    cases = sum(Unadjusted_cases, na.rm = TRUE),
    method1 = sum(method1_adjusted_cases, na.rm = TRUE),
    method2 = sum(method2_adjusted_cases, na.rm = TRUE),
    method3 = sum(method3_adjusted_cases, na.rm = TRUE),
    method4 = sum(method4_adjusted_cases, na.rm = TRUE)
  )
print(paste0("total number of cases year is :::",
    summary_dfs_year))


## Mortalities

summary_dfs_year_deaths<-Summary_df |>
  group_by(Year) |>
  summarise(
    deaths = sum( undadjusted_deaths, na.rm = TRUE),
    method1 = sum(method1_adjusted_deaths, na.rm = TRUE),
    method2 = sum(method2_adjusted_deaths, na.rm = TRUE),
    method3 = sum(method3_adjusted_deaths, na.rm = TRUE),
    method4 = sum(method4_adjusted_deaths, na.rm = TRUE)
  )
print(paste0("total number of deaths year is :::",
             summary_dfs_year_deaths))
## All the cases were slightly below the reported CRVSS reports


## Get the deaths from CRVSS report 2017 through 2024
deaths_crvs<-readRDS("deaths_crvs.rds")
deaths_crvs|>filter(`National/county` =="Kenya")
## ==========================================
cvrs_national <- deaths_crvs |>
  # filter(cause_of_death=="Diabetes")|>
  group_by(year, gender, age_group=age_category) |>
  reframe(deaths = sum(deaths)) |>
  ungroup()

## The data here gives the proportion of deaths by age, county, year and gender all deaths as per the civil registration vital statistics reports

crvs_county <- deaths_crvs |>
  # filter(cause_of_death=="Diabetes")|>
  filter(`National/county`!="Kenya")|>
  group_by(year, gender, age_category, `National/county`) |>
  reframe(deaths = sum(deaths),
          proportion=mean(proportion)) |>
  ungroup()

crvs_county1 <- crvs_county |>
  mutate(
    year = as.integer(year),
    `National/county` = case_when(
      `National/county` == "Muranga" ~ "Murang'a",
      TRUE ~ `National/county`
    ),
    age_category = case_when(
      age_category %in% c("01-Apr", "April-1") ~ "1-4",
      age_category %in% c("05-Sep", "Sep-05") ~ "5-9",
      age_category %in% c("14-May", "May-14") ~ "5-14",
      age_category == "Oct-14" ~ "10-14",
      TRUE ~ age_category
    ),
    age_group = case_when(
      age_category %in% c("neonatal", "<1") ~ "0 - 1",
      TRUE ~ age_category
    )
  ) |>
  ## Subset the data from 2022 and 2023 to match the KHIS individual level data (case data) tracker data
  filter(year %in% c(2022, 2023, 2024))

crvs_county1 |>
 group_by(year)|>
  summarise(nn = sum(deaths, na.rm = T),
            nn1=sum(proportion,na.rm = T))

## Get the actual deaths from crvs and apply the proportion
data_crvs10band <-readxl::read_excel("Burden of Disease Analysis.xlsx", sheet = "10 year band")
data_crvs10band|>
  group_by(year, gender) |>
  summarise(total_deaths = sum(deaths, na.rm = TRUE), .groups = "drop") |>
  pivot_wider(names_from = gender, values_from = total_deaths)

# 2. Deaths by age group – latest year (2024)
data_crvs10band |>
  filter(gender != "Total") |>
  group_by(year, `Age Group`, gender) |>
  summarise(deaths = sum(deaths), .groups = "drop") |>
  pivot_wider(names_from = gender, values_from = deaths) |>
  View()
## Deaths by causes 
cause_crvss<-fread("Burden of Disease Analysis - clean_deaths_cause.csv")|>
select(1:6)
cause_crvss|>group_by(year)|>reframe(total_cases=sum(deaths))
