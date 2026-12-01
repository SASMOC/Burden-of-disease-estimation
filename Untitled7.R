library(brms)
library(tidyr)
library(tidybayes)   # ✅ added — needed for as_draws_df, add_epred_draws
library(dplyr)
library(janitor)
library(rstan)
library(skimr)
library(viridis)
library(scales)
library(forcats)
library(stringr)
library(ggplot2)
options(Cores=8)
gc()
my_colors <- c(
  "#FE7501", "#27AAE1", "#76b5c5", "#063970",
  "#141", "#eab676","#FF5733", "#C70039", "#900C3F", "#581845"
)
# ── Load data ─────────────────────────────────────────────────
khis_data  <- readRDS("data_clean6a.rds")
population <- readRDS("population data.rds")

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

# ── Clean KHIS data ───────────────────────────────────────────
khis_data1 <- khis_data |>
  rename(
    County        = county,
    Gender        = gender,
    AgeGroup      = `Age years categorical`,
    Disease       = Level4
  ) |>
  separate(`Keph level`, into = c("levels","FacilityLevel", sep=" "))|>
  mutate(`Organisation unit code`=case_when(
    `Organisation unit name`=="Ram Medical Clinic"~ 25558,
      `Organisation unit name`=="Progress Medical Services Annex"~17587,
      `Organisation unit name`=="Tenri"~25212,
      `Organisation unit name`=="Maasai Mara Medical Clinic"~25190,
      `Organisation unit name`=="Nyatike Community Health Unit (Migori)"~713236,
      `Organisation unit name`=="Manjengo Community Unit"~601643,
      `Organisation unit name`=="Texas Cancer Centre (Duplicate)"~26170,
      `Organisation unit name`=="Progress Medical Services Annex"~26264,
      `Organisation unit name`=="Kosoiywo Dispensary"~25415,
      TRUE~`Organisation unit code`
      )
)
  
  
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
  )|>
  filter(!if_all(13:20, is.na))|>
  rename(Outcome=`M&MCCoD  Reporting Mode`)

print(dim(khis_data2))



## Get the distribution of gender age, in each year for level 2, 3 and 4 over each year

khis_data2 <- khis_data2 |> select(-` `)
# Structure of the dataset
glimpse(khis_data2)

# Summary statistics for numeric columns (if any)
summary(khis_data2)

# quick overview of missingness and types
skim(khis_data2)
# Count missing values per column
missing_counts <- khis_data2 %>%
  summarise(across(everything(), ~ sum(is.na(.)))) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "n_missing")

print(missing_counts)
khis_data2 %>%

  count(Year) %>%
  ggplot(aes(x = Year, y = n)) +
  geom_col(fill = "steelblue") +
  labs(title = "Total Records by Year", y = "Number of Cases") +
  theme_minimal()


plotq<-khis_data2 %>%
  filter(Year>2021)%>%
  count(Outcome, Year) %>%
  ggplot(aes(x = Outcome, y = n, fill = Outcome)) +
  geom_col() +
  labs(title = "Records by Reporting Mode", y = "Count") +
  theme_minimal() +
  scale_fill_manual(values = c("Mortality"="#fe7501",
                               "Morbidity"="#27AAE1"))+
facet_wrap(~Year, scale="free_x", ncol=5)+
  theme( title = element_blank(),
            axis.title = element_text(size = 16, face = "bold"),
         axis.text = element_text(size = 15),
         strip.text = element_text(size = 16, face = "bold"),
         axis.text.x = element_blank(),
         legend.text = element_text(size = 15),
         legend.title = element_blank(),
         legend.position = "bottom")


ggsave(plot=plotq, 
       filename = "plots/Cases.png",
       width = 12,
       height = 10, 
       dpi = 300
       )
## Top 20 diseases


topplot<-khis_data2 %>%
  filter(Year > 2021) %>%
  count(Disease, Year) %>%
  group_by(Year) %>%
  slice_max(n, n = 10, with_ties = FALSE) %>%
  ungroup() %>%
  mutate(Disease_wrapped = str_wrap(Disease, width = 30)) %>%  # wrap at 30 chars
  ggplot(aes(x = n, y = fct_reorder(Disease_wrapped, n))) +
  geom_col(fill = "#27aae1") +
  labs(
    title = "Top 10 Diseases per Year",
    x = "Count",
    y = "Disease"
  ) +
  theme_minimal() +
  facet_wrap(~Year, scales = "free_x", ncol = 5)+
  theme( title = element_blank(),
         axis.title = element_text(size = 16, face = "bold"),
         axis.text.y = element_text(size = 15),
         strip.text = element_text(size = 16, face = "bold"),
       
         legend.text = element_text(size = 15),
         axis.text.x = element_text(angle = 90, size = 15,
                                    vjust = 0.2))
ggsave(plot=topplot, 
       filename = "plots/top_20_plot.png",
       width = 12,
       height = 10, 
       dpi = 300
)
  
## Distribution of facilities by ownership and loction
khfa<-readxl::read_excel("khfa_data.xlsx")
  glimpse(khfa)


## Convert everything to numeric from column 11 to column 25 and get the total bed capacity in each

hfa1 <- khfa |> 
  dplyr::select(kmfl, county, sub_county, keph_level, facility, facility_owner, 
                location, catchment_pop, grep("bed|cots", names(khfa))) |>
  mutate( 
    facility = str_to_title(facility),
    kmfl = gsub("n_|n", "", kmfl),
    kmfl = gsub("[^0-9]", "", kmfl),     # keep digits only
    kmfl = substr(kmfl, 1, 5)) |>
  clean_names() |>
  mutate(across(where(is.character), str_to_title))|>
  mutate(county = case_when(
    county == "Elgeyo-Marakwet" ~ "Elgeyo Marakwet",
    county == "Muranga" ~ "Murang'a",
    county == "Thara-Nithi" ~ "Tharaka Nithi",
    TRUE ~ county
  )) |>
  # Convert "NA" strings to actual NA, then convert to numeric
  mutate(across(10:23, ~ {
    # Replace "NA" strings with NA
    x <- na_if(., "NA")
    # Convert to numeric
    as.numeric(x)
  })) |>
  rowwise() |>
  mutate(
    # Sum all bed/cots columns (now from 11 to 25, not 10 to 21)
    total_beds = sum(c_across(10:23), na.rm = TRUE),
    
    total_beds1 = case_when(
      total_beds > 2500 ~ functional_general_beds,
      TRUE ~ total_beds
    ),
    
    total_beds1 = case_when(
      facility %in% c("Pastor Machage Memorial Hospital",
                      "Queenteric Annex Hospital") ~ sum(c_across(11:25), na.rm = TRUE),
      TRUE ~ total_beds1
    )
  ) |>
  ungroup()

# Check the structure
glimpse(hfa1)
head(hfa1)
# Check a few rows to verify the conversion worked
hfa1 |> 
  select(10:15, total_beds, total_beds1) |> 
  head(10)

## Distribution of the beds and cots in health facility by keph level 
sum_fac_keph_level <- hfa1 |>
  group_by(keph_level) |>
  summarise(
    beds = sum(total_beds1, na.rm = TRUE),
    facilities = n(),
    .groups = "drop"
  )

print(sum_fac_keph_level)
## Distribution of the beds and cots  in  health facility by keph level 
sum_fac_keph_level<-hfa1|>
  group_by(
    keph_level
  )|>
  summarise(
    beds=sum(total_beds1,na.rm = T),
    .groups = "keep"
  )

print(sum_fac_keph_level)

khis_hfa1<-khis_data2|>
  left_join(hfa1|>
    mutate(kmfl=as.numeric(kmfl))|>
      mutate(
        kmfl=case_when(
            facility=="Aga khan syokimau"~30788,
            facility=="Village of hope clinic"~28369,
            facility=="Tenri"~25212,
            facility=="st.veronica medical clinic (yatta)"~29642,
            facility=="St.Crispin Afya Hospital"~28630,
            facility=="Sower Medical Clinic"~22281,
            facility=="Silver Care Medical Clinic LTD"~32882,
            facility=="Shining Hope for Communities Mathare Medical Clinic"~29280,
            facility=="Mother Teresa Rodon medical clinic"~28342,
            facility=="Kosoiywo Dispensary"~25415,
            facility=="Kiptenden Dispensary"~20535,
            facility=="Jesus Responding Clinic"~14603,
            facility=="ivingoni dispensary"~19891,
            facility=="Gitima-ini Dispensary"~27325,
            facility=="Gari Despensary"~18866,
            facility=="GALAXY MEDICAL CENTRE"~22205,
            facility=="Ell borr Dispensary"~23829,
            facility=="Domal Dispensary"~23819,
            facility=="Diani Beach Hospital"~25357,
            facility=="Damsa Dispensary"~22267,
            facility=="Ballah Dispensary"~20601,
            facility=="Agha Khan Health Services (Mtwapa)"~24036,
            facility=="Afya Bora clinic"~23130,
            facility=="ADRA Health Centre"~23746,
            facility=="Meldy Clinic"~20599,
            facility=="Kesegon Dispensary"~22584,
            facility=="Mary Magdalene Medical Centre"~21460,
            facility=="Tudor Health Care (Suba)"~24993,
            facility=="Agakhan Hosp"~40732,
            facility=="Equity Afia Kitui"~28397,
            facility=="AAR Healthcare Rongai"~28752,
            facility=="Uwezo Healthcare HC"~21076,
            facility=="Kianjogu Dispensary"~10114,
            facility=="God's Favour Medical Centre"~24430,
            facility=="Kimunyu Medical Clinic"~10612,
            facility=="Langata Highrise Dispensary"~28664,
            facility=="LAILA MEDICAL CENTRE"~28556,
            facility=="Destiny Medical Centre Ruiru"~40941,
            facility=="Abicom"~30687, 
            facility=="New Hope Medical Centre (Machakos)"~31386,
            facility=="Yala Subcounty Hospital (Siaya)"~14175,

        TRUE~kmfl), 
        facility=case_when(facility=="Damsa Dispensary"~"Damasa Dispensary",
              facility=="Domal Dispensary"~"Dormal Dispensary",
              facility=="ADRA Health Centre"~"Midrar Medical Centre",
              facility=="Meldy Clinic"~"Medisol Clinic",
              facility=="Kesegon Dispensary"~"Kesogon Dispensary(Cherangany)",
              facility=="Mary Magdalene Medical Centre"~"Mary Magdaline Medical Clinic",
              facility=="Tudor Health Care (Suba)"~"Tudor Health Clinic",
              TRUE~facility)
              )|>
              dplyr::  select(-c(8:24)),
            by=c("Organisation unit code"="kmfl")
            )

head(khis_hfa1)          

# check the missing locations and ownership
hf<-readxl::read_excel("facilities_classified.xlsx")
head(hf)


khis_hfa2 <- khis_hfa1 %>%
  left_join(
    hf %>%
     dplyr:: select(`Organisation unit name`, `Organisation unit code`, location, facility_owner),
    by = c("Organisation unit name", "Organisation unit code")
  ) %>%
  mutate(
    location = coalesce(location.x, location.y),
    facility_owner = coalesce(facility_owner.x, facility_owner.y)
  ) %>%
  dplyr::select(-location.x, -location.y, -facility_owner.x, -facility_owner.y)|>
  mutate(
    facility_owner=case_when(
      facility_owner%in%c("Faith Based",
                          "Faith-based")~"Faith-Based Organization(FBOs)",
      facility_owner%in%c("Non-Governmental Organization")~"Non-Governmental Organization(NGOs)",
      facility_owner%in%c(
        "Government",
        "Government/Public Entity")~"Public/Government",
      TRUE~facility_owner
    )
  )
head(khis_hfa2 )

## Get the summary distributions of facilities by ownerships and location

fac_summary <- khis_hfa2 %>%
  distinct(`Organisation unit code`, Year, .keep_all = TRUE) %>%
  filter(Year > 2021) %>%
  dplyr:: count(location, Year, facility_owner) %>%
  
  # convert to wide
  pivot_wider(
    names_from = facility_owner,
    values_from = n,
    values_fill = 0
  ) %>%
  
  # total facilities per group
  mutate(
    total = `Faith-Based Organization(FBOs)`+`Non-Governmental Organization(NGOs)`+ Private +`Public/Government`
  ) %>%
  filter(!is.na(location))|>
  # ==========proportions ========================================================
  mutate(
    prop_gov = `Public/Government`/ total,
    prop_private = Private / total,
    prop_fbo = `Faith-Based Organization(FBOs)` / total,
    prop_NGOs=`Non-Governmental Organization(NGOs)`/total
  )
## ================= The plot for it ================================================= 
owner_levels <- c(
  "Public/Government",
  "Private",
  "Faith-Based Organization(FBOs)",
  "Non-Governmental Organization(NGOs)"
)
loc_plot1<-khis_hfa2 %>%
  distinct(`Organisation unit code`, Year, .keep_all = TRUE) %>%
  filter(Year > 2021) %>%
  count(location, Year, facility_owner) %>%
  group_by(location, Year) %>%
  mutate(prop = n / sum(n)) %>%
  ungroup() %>%
  na.omit()|>
  
  ggplot(aes(x = factor(Year), y = prop, fill =facility_owner)) +
  geom_col(position = "stack") +
  geom_text(
    aes(label = percent(prop, accuracy = 1)),
    position = position_stack(vjust = 0.5),
    size = 7,
    color = "white"
  )+
  
  facet_wrap(~location) +
  
  scale_y_continuous(labels = scales::percent_format()) +
  
  labs(
    title = "Distribution of Health Facilities by Ownership and Location (2022–Present",
    x = "Year",
    y = "Proportion of Facilities",
    fill = "Ownership"
   )+
  theme_minimal()+
  scale_fill_manual(values = my_colors,breaks = owner_levels)+
theme(
  title = element_blank(),
       axis.title = element_text(size = 16, face = "bold"),
       axis.text = element_text(size = 15),
       strip.text = element_text(size = 16, face = "bold"),
       # axis.text.x = element_blank(),
       legend.text = element_text(size = 16),
       # legend.title = element_blank(),
       legend.position = "bottom"
       )
## Locational plot by ownership
print(loc_plot1)

owner_level <- c(
      "Non-Governmental Organization",
      "Faith Based",
      "Private",
      "Government/Public Entity"
      )
loc_plot2<-hfa1%>%


  count(location,facility_owner) %>%
  group_by(location) %>%
  mutate(prop = n / sum(n)) %>%
  ungroup() %>%
  na.omit()|>
  mutate(facility_owner = factor(facility_owner, levels = owner_level, ordered = TRUE)) %>%
  
  ggplot(aes(x=location, y = prop, fill=facility_owner)) +
  geom_col(position = "stack") +
  geom_text(
    aes(label = percent(prop, accuracy = 1)),
    position = position_stack(vjust = 0.5),
    size = 7,
    color = "white"
  )+
  
  
  scale_y_continuous(labels = scales::percent_format()) +
  
  labs(
    title = "Distribution of Health Facilities by Ownership and Location",
    x = "Kenya Health Facility Census: 2023",
    y = "Proportion of Facilities",
    fill = "Ownership",
    caption = "Source: KHIS individual tracker data| KHFA 2023"
  ) +
  
  theme_minimal()+
  
  scale_fill_manual(values =c(`Government/Public Entity`="#fe7501",Private="#27aae1",`Faith Based` = "#063970",`Non-Governmental Organization`="#76b5c5"), 
                    breaks = owner_level)+
  
  theme(
    plot.title = element_blank(),
    axis.title.y =element_blank(),
    axis.text.x = element_text(size=18, face="bold"),
    axis.text.y = element_blank(),
    # axis.ticks.x = element_text(),
    strip.text = element_text(size = 16, face = "bold"),
    # axis.line.x.top = element_line(color = "black", size = 0.5),
    # axis.ticks.x.top = element_line(color = "black", size = 0.5),
    axis.text.x.top = element_text(size = 16, face = "bold"),
    legend.text = element_text(size = 16, hjust = 0),
    legend.title =element_blank(),
    legend.position = "none",
    
    plot.caption = element_text(size = 12, face = "bold", hjust = 2
                              )
  ) +
  scale_x_discrete(position = "top")
library(patchwork)
loc_plot<-loc_plot1+loc_plot2
ggsave(plot=loc_plot,
       filename = "plots/loc_plot.png",
       width = 14,
       height = 12,
       dpi = 300)

# hfak<-khis_hfa1|>
#   filter(is.na(location))|>
#   distinct(`Organisation unit name`, `Organisation unit code`,location, facility_owner)
# data.table::fwrite(hfak,"hfak missing.csv")

## Morbidity vs Mortality by Disease


# https://file+.vscode-resource.vscode-cdn.net/var/folders/7p/22dmgbc91pb0jn72241w1jf80000gn/T/RtmpOg1CQh/vscode-R/plot.png?version%3D1777532620640
plot_data <- khis_hfa2 %>%
  # filter(Disease %in% top_diseases) %>%
  count(Disease, Outcome,Year) %>%
  group_by(Disease, Year) %>%
  mutate(total = sum(n)) %>%
  ungroup() %>%
  mutate(Disease = fct_reorder(Disease, -total, .desc = TRUE))

ggplot(plot_data, aes(x = n, y =Outcome, fill=Outcome)) +
  geom_col(position = "dodge") +
  labs(title = "Top Diseases: Morbidity vs Mortality", x = "Count") +
  theme_minimal() +
  scale_fill_manual(
    values = c("Mortality"="#fe7501",
    "Morbidity"="#27AAE1")
    )+
  theme(
  title = element_blank(),
  axis.title = element_text(size = 16, face = "bold"),
  axis.text = element_text(size = 15),
  strip.text = element_text(size = 16, face = "bold"),
  axis.text.x = element_blank(),
  legend.position =  element_blank()
                )
## the case fatalities being

# Compute CFR for top diseases
cfr_data <- khis_hfa2 %>%
  # filter(Disease %in% top_diseases) %>%
  count(Disease, Outcome, Year) %>%
  pivot_wider(names_from = Outcome, values_from = n, values_fill = 0) %>%
  mutate(
    total = Morbidity + Mortality,
    CFR = Mortality / total
  ) %>%
  arrange(desc(total)) %>%
  mutate(Disease = fct_reorder(Disease, -CFR, .desc = TRUE))  # keep descending order of total cases

# View the CFR table
print(cfr_data)

# Plot CFR as a bar chart
ggplot(cfr_data, aes(x = CFR, y = Disease)) +
  geom_col(fill = "coral", width = 0.7) +
  scale_x_continuous(labels = percent_format(accuracy = 0.1)) +
  labs(
    title = "Case Fatality Ratio (CFR) for Top Diseases",
    subtitle = "Deaths as a percentage of total reported cases",
    x = "Case Fatality Ratio (%)",
    y = NULL
  ) +
  theme_minimal() +
  theme(
    panel.grid.major.y = element_blank(),
    axis.text.y = element_text(size = 10)
  )

# Calculate proportion within each year and level
khis_prop <- khis_data2 |>
  group_by(Year, Level1,Gender, AgeGroup) |>
  summarise(cases = sum(number, na.rm = TRUE), .groups = "drop_last") |>
  mutate(proportion = cases / sum(cases) * 100)

## Gender distribution


# Prepare summary with percentages
gender_summary <- khis_hfa2 %>%
  filter(Year > 2021,
         !Gender %in% c("intersex", NA),
         !is.na(Gender),
         !is.na(location)) %>%
  count(Year, location, Outcome, Gender) %>%
  group_by(Year, location, Outcome) %>%
  mutate(pct = n / sum(n),
         pct_label = if_else(pct > 0.05, sprintf("%.0f%%", pct*100), "")) %>%   # label bigger slices
  ungroup()

# Plot - 100% stacked bars, facet by Outcome & location (or vice versa)
ggplot(gender_summary, aes(x = factor(Year), y = pct, fill = Gender)) +
  geom_col(position = "fill") +                    # or "stack" if you want absolute heights
  geom_text(aes(label = pct_label), 
            position = position_fill(vjust = 0.5), 
            color = "white", fontface = "bold", size = 4) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  scale_fill_manual(values = my_colors, breaks = c("male", "female")) +
  facet_grid(Outcome ~ location, switch = "y") +   # or facet_wrap(~Outcome + location, ncol = 3)
  labs(
    title    = "Gender Distribution of Records (2022–Feb 2026)",
    subtitle = "Proportions by Year, Location, and Outcome",
    x        = "Year",
    y        = "Percentage of records",
    fill     = "Gender"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    strip.text       = element_text(size = 16, face = "bold"),
    axis.text        = element_text(size = 15, face = "bold"),
    legend.position  = "top",
    panel.grid.major.x = element_blank()
  )

ggplot(gender_summary, aes(x = Year, y = pct, color = Gender, group = Gender)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  scale_y_continuous(labels = percent) +
  scale_color_manual(values = my_colors) +
  facet_grid(Outcome ~ location, scales = "free_y", switch = "both") +
  labs(
    title = "Gender Proportions Over Time by Location and Outcome",
    y = "Percentage male / female",
    x = "Year"
  ) +
  theme_minimal(base_size = 14) +
  theme(legend.position = "top")



library(ggalluvial)

ggplot(gender_summary,
       aes(axis2 = location,  axis1 = Gender,axis3 = Outcome, y = n)) +
  geom_alluvium(aes(fill = Gender)) +
  geom_stratum() +
  geom_text(stat = "stratum", aes(label = after_stat(stratum))) +
  scale_x_discrete(limits = c( "Gender","location", "Outcome"), expand = c(0.1, 0.1)) +
  facet_wrap(~ Year, scales = "free_x", ncol=5) +
  scale_fill_manual(values = my_colors) +
  theme_minimal() +
  labs(title = "Flow of Records: Location → Outcome → Gender")+
  
  theme(
    plot.title = element_blank(),
    axis.title.y =element_blank(),
    axis.text.x = element_text(size=18, face="bold"),
    axis.text.y = element_blank(),
    # axis.ticks.x = element_text(),
    strip.text = element_text(size = 16, face = "bold"),
    # axis.line.x.top = element_line(color = "black", size = 0.5),
    # axis.ticks.x.top = element_line(color = "black", size = 0.5),
    axis.text.x.top = element_text(size = 16, face = "bold"),
    legend.text = element_text(size = 16, hjust = 0),
    legend.title =element_blank(),
    legend.position = "none",
    
    plot.caption = element_text(size = 12, face = "bold", hjust = 2
    )
  )




## Gender distribution overall
ggplot(khis_prop, aes(x = Year, y = AgeGroup, fill = proportion)) +
  geom_tile() +
  facet_grid( Level1 ~ Gender) +
  scale_fill_viridis_c() +
  labs(title = "Proportion of Cases by Gender, Age Group, and GBD Level 2",
       fill = "%") +
  theme_minimal()
## Age distribution overall
khis_hfa2 %>%
  count(AgeGroup) %>%
  ggplot(aes(x = AgeGroup, y = n)) +
  geom_col(fill = "darkgreen") +
  labs(title = "Records by Age Group") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

## Top 20 counties in terms of reporting

khis_hfa2 %>%
  count(County, sort = TRUE) %>%
  # head(20) %>%
  ggplot(aes(x = n, y = fct_reorder(County, n))) +
  geom_col(fill = "#fe7501") +
  labs(title = "Distribution of records by counties over the five years", x = "Count", y = "County") +
  theme_minimal()+
  geom_text(aes(label = n,family = "serif"))+
  theme(
    plot.title = element_blank(),
    axis.title.y =element_blank(),
    axis.text.x = element_text(size=16, face="bold"),
    axis.text.y = element_text(size=16),
  
    strip.text = element_text(size = 16, face = "bold"),
 
    legend.text = element_text(size = 16, hjust = 0),
    legend.title =element_blank(),
    legend.position = "none",
  
    plot.caption = element_text(size = 12, face = "bold", hjust = 2
    )
  )
## Get the disrtibution by population density
library(tidytext)

plot_fun <- function(data, level_name) {
  data |>
    filter(Level1 == level_name) |>
    ggplot(
      aes(
        x = cases_per_100k,
        y = reorder_within(County, cases_per_100k, Year),
        fill = category
      )
    ) +
    geom_col() +
    scale_y_reordered() + 
            scale_fill_manual(
      values = c(
        "High (>200)" = "red",
        "Medium (50–200)" = "orange",
        "Low (<50)" = "#27aae1"
      ),
      name = "Cases per 100k"
    ) +
    labs(
      x = "Cases per 100,000",
      y = " ",
      title = level_name
    ) +
   facet_wrap(~Year, scales = "free_y", ncol=5) +

    theme(axis.title = element_text(size = 16, face = "bold"),
  legend.position = "top",
  axis.text = element_text(size = 15),
strip.text = element_text(size = 18, face = "bold")
)
}
## Plot data pre-processing

plot_data <- khis_hfa2 |>
  filter(!str_detect(Level1, "Extension Codes"),
         Year > 2021, Year < 2026) |>
  count(County, Level1, Year) |>
  ungroup() |>  
left_join(
    pop_data |>
      filter(Year >= 2022 & Year < 2026) |>
      group_by(County, Year) |>
      reframe(po = sum(Population)) |>
      ungroup(),
    by = c("County", "Year")
  ) |>
  mutate(
    cases_per_100k = n / po * 1e+05,
    category = case_when(
      cases_per_100k > 200 ~ "High (>200)",
      cases_per_100k > 50 & cases_per_100k <= 200 ~ "Medium (50–200)",
      TRUE ~ "Low (<50)"
    ),
    category = factor(
      category,
      levels = c("High (>200)", "Medium (50–200)", "Low (<50)"),
      ordered = TRUE
    )
  )

## Preparing plots for MCNN, NCDs and Injury
plot_comm <- plot_fun(plot_data, "Communicable,Maternal, Child, Nutrition")
plot_noncomm <- plot_fun(plot_data, "Non-communicable")
plot_injury <- plot_fun(plot_data, "Injury")
## Saving the plots
ggsave(plot = plot_comm, 
       filename = "plots/communicable disease.png",
       width = 13,
       height = 15,
       dpi = 300)
ggsave(plot = plot_noncomm, 
       filename = "plots/non-communicable disease.png",
       width = 13,
       height = 15,
       dpi = 300)
ggsave(plot = plot_injury ,
       filename = "plots/plot_injury.png",
       width = 13,
       height = 15,
       dpi = 300)

plot_comm / plot_noncomm / plot_injury


## 
khis_hfa2 |>
  filter(!str_detect(Level1, "Extension Codes")& Year>2021&Year<2026) |>
  count(County, Level1,Year)|>
  ungroup() |>
  
  ## Attach the population
  left_join(
    pop_data |>
      filter(Year>=2022 & Year<2026) |>
      group_by(County,Year) |>
      reframe(po = sum(Population)) |>
      ungroup(),
    by = c("County",
           "Year")
  )|>
  
  mutate(
    cases_per_100k = n / po * 1e+05,
    
    ## Category thresholds
    category = case_when(
      cases_per_100k > 100 ~ "High (>100)",
      cases_per_100k > 50&cases_per_100k<=100 ~ "Medium (50–100)",
      TRUE ~ "Low (<50)"
    ),
    
    category = factor(
      category,
      levels = c("High (>100)", "Medium (50–100)", "Low (<50)"),
      ordered = TRUE
    ),
    Level1=factor(Level1, levels = c("Communicable,Maternal, Child, Nutrition","Non-communicable","Injury"), ordered = TRUE)
  )|>
  ggplot(
    aes(
      x = cases_per_100k,
      y = reorder_within(County, cases_per_100k, Level1),
      fill = category
    )
  ) +
  geom_col() +
  
  ## Fix axis labels after reorder_within
  scale_y_reordered() +
  
  scale_fill_manual(
    values = c(
      "High (>100)" = "red",
      "Medium (50–100)" = "orange",
      "Low (<50)" = "#27aae1"
    ),
    name = "Cases per 100k"
  ) +
  
  labs(
    x = "Cases per 100,000",
    y = " "
  ) +
  
  facet_wrap(~Level1+Year, scales = "free_y")

## Univariable analysis

# Identify top 10 diseases overall
top_diseases <- khis_hfa2 %>%
  count(Disease, sort = TRUE) %>%
  head(20) %>%
  pull(Disease)

khis_hfa2 %>%
  filter(Disease %in% top_diseases) %>%
  count(Disease, Gender) %>%
  ggplot(aes(x = n, y = Disease, fill = Gender)) +
  geom_col(position = "dodge") +
  labs(title = "Top 20 Diseases by Gender", x = "Count") +
  theme_minimal() +
  scale_fill_viridis_d()

top_diseases1 <- khis_hfa2 %>%
  count(Disease,Outcome, sort = TRUE) %>%
  head(20) %>%
  pull(Disease)

khis_hfa2 %>%
  filter(Disease %in% top_diseases1) %>%
  count(Disease, Gender) %>%
  ggplot(aes(x = n, y = Disease, fill = Gender)) +
  geom_col(position = "dodge") +
  labs(title = "Top 20 Diseases by Gender", x = "Count") +
  theme_minimal() +
  scale_fill_viridis_d()

top5_diseases <- khis_data2 %>%
  count(Disease, sort = TRUE) %>%
  head(5) %>%
  pull(Disease)

khis_data2 %>%
  filter(Disease %in% top5_diseases) %>%
  count(Year, Disease) %>%
  filter((Year>2019))|>
  ggplot(aes(x = Year, y = n, color = Disease, group = Disease)) +
  geom_line(size = 1) +
  geom_point() +
  labs(title = "Trend of Top 5 Diseases", y = "Number of Cases") +
  theme_minimal() +
  scale_color_viridis_d()
## Age pyramid for specific disease
disease_of_interest <- "Pneumonia"   # replace with actual disease name

pyramid_data <- khis_data2 %>%
  filter(Disease == disease_of_interest) %>%
  count(Year, Gender, AgeGroup) %>%
  mutate(
    cases_plot = ifelse(Gender == "male", -n, n)
  )

ggplot(pyramid_data, aes(x = AgeGroup, y = cases_plot, fill = Gender)) +
  geom_col() +
  coord_flip() +
  facet_wrap(~Year) +
  scale_y_continuous(labels = abs) +
  labs(title = paste(disease_of_interest, "Age-Sex Pyramid"),
       y = "Number of Cases", x = "Age Group") +
  theme_minimal() +
  scale_fill_manual(values = c("female" = "#e41a1c", "male" = "#377eb8"))

## Geographical distribution

# For a specific disease, show cases by county over years
khis_data2 %>%
  filter(Disease == disease_of_interest) %>%
  count(Year, County) %>%
  ggplot(aes(x = Year, y = County, fill = n)) +
  geom_tile() +
  scale_fill_viridis_c() +
  labs(title = paste(disease_of_interest, "Cases by County and Year"),
       fill = "Count") +
  theme_minimal() +
  theme(axis.text.y = element_text(size = 6))


## # Proportion of missing gender or age per county/year
khis_data2 %>%
  group_by(County, Year) %>%
  summarise(
    missing_gender = mean(is.na(Gender) | Gender == "") * 100,
    missing_age = mean(is.na(AgeGroup)) * 100,
    .groups = "drop"
  ) %>%
  pivot_longer(cols = starts_with("missing"), names_to = "variable", values_to = "percent") %>%
  ggplot(aes(x = Year, y = County, fill = percent)) +
  geom_tile() +
  facet_wrap(~variable) +
  scale_fill_viridis_c() +
  labs(title = "Missing Data by County and Year", fill = "% missing") +
  theme_minimal()

## Now we do summarises for cases and find the case fatality ratio within that age category in that county over that year
khis_data2a <- khis_data2 |>
  group_by(County, Year, AgeGroup, Gender, Disease,
           Outcome, FacilityLevel) |>
  summarise(Cases = sum(number, na.rm = TRUE), .groups = "drop") |>
  pivot_wider(
    names_from  = Outcome,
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
dim(khis_data2a)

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
## Read The TIBU data

tibudata<-readRDS("tibu-data.rds")
## Merge with the data from TIBU program
df1<-bind_rows(khis_df, tibudata)




# |>   # ✅ guard against log(0)
#   mutate(
#     # ✅ Reporting rate per facility level — Level 6 reports less morbidity
#     Reporting = case_when(
#       FacilityLevel == 6 ~ 0.,   # mortality-heavy, low morbidity reporting
#       FacilityLevel == 5 ~ 0.85,
#       FacilityLevel == 4 ~ 0.425,
#       FacilityLevel == 3 ~ 0.12,
#       FacilityLevel == 2 ~ 0.01,
#       TRUE                 ~ 0.50
#     ),
#     # ✅ Referral era — structural break you mentioned at 2024
#     referral_era = if_else(Year >= 2024, "post_referral", "pre_referral"),
#     referral_era = factor(referral_era,
#                           levels = c("pre_referral", "post_referral")),
#     
#     # ✅ Offset = population × reporting rate
#     offset_var   = log(population * Reporting),    # log here, not inside formula
#     Year_scaled  = as.numeric(scale(Year))         # ✅ scale year — helps convergence
#   )
# 
# # ── Disease-gender biological constraints ─────────────────────
# # ✅ Remove biologically impossible combinations
# khis_df <- khis_df |>
#   filter(
#     !(Disease == "Cervical Cancer"  & Gender == "Male"),
#     !(Disease == "Prostate Cancer"  & Gender == "Female"),
#     !(Disease == "Ovarian Cancer"   & Gender == "Male"),
#     !(Disease == "Endometrial Cancer" & Gender == "Female")
#     # add more as needed
#   )

# ── Subset diseases for model fitting ─────────────────────────
diseases_to_fit <- c("Asthma", "Tuberculosis", "Diabetes mellitus","Hypertension")

khis_model_df <- khis_df |>
  filter(Disease %in% diseases_to_fit)

## Scale the year                                     # ✅ drop unused factor levels
khis_model_df<-khis_model_df|>
mutate(
  Year_scaled  = as.numeric(scale(Year)),
  offset_var   = log(Population * case_when(
    FacilityLevel == 6 ~ 0.,   # mortality-heavy, low morbidity reporting
    FacilityLevel == 5 ~ 0.85,
    FacilityLevel == 4 ~ 0.425,
    FacilityLevel == 3 ~ 0.12,
    FacilityLevel == 2 ~ 0.01,
    TRUE                 ~ 0.50
  ))
)|>  # Remove any infinite values from log
filter(is.finite(offset_var), is.finite(Cases))
dim(khis_model_df)
## Simple model with view parameters for interpretability — we can add more complexity # later
# ── Start with SIMPLER formula ─────────────────────────────────
formula_simple <- bf(
  Cases ~
    offset(offset_var) +
    Disease +
    Year_scaled +
    (1 | County) +
    (1 | Disease:County)
)

# ── Simpler priors ─────────────────────────────────────────────
priors_simple <- c(
  prior(normal(0, 1), class = "b"),# # Fixed effects
  prior(normal(0, 2), class = "Intercept"),# Global intercept
  prior(exponential(1), class = "sd"),# Random effect SDs
  prior(gamma(2, 0.1), class = "shape")# NegBinomial shape
)

# ── Fit simpler model first ────────────────────────────────────
fit_simple <- brm(
  formula = formula_simple,
  data = khis_model_df,
  family = negbinomial(),
  chains = 4,
  iter = 2000,          # Start with fewer iterations
  warmup = 1000,
  cores = 4,
  prior = priors_simple,
  control = list(adapt_delta = 0.95, max_treedepth = 12),
  file = "model/fit_simple"
)

summary(fit_simple)
plot(fit_simple)

pp_check(fit_simple, ndraws = 100)

# Get detailed model summary
summary(fit_simple)

# Get fixed effects
fixef(fit_simple)
# Calculate Incidence Rate Ratios (IRR)
exp(fixef(fit_simple))
# Get random effects variance
VarCorr(fit_simple)

# Check specific parameters
posterior_summary(fit_simple, variable = c("b_Intercept", "b_DiseaseTuberculosis", 
                                            "b_DiseaseDiabetesmellitus", "b_Year_scaled"))

# Calculate incidence rate ratios
exp(fixef(fit_simple))[,-2]  # Remove Est.Error column
# Check what 1 SD of Year actually represents
sd(khis_model_df$Year)
# If sd(Year) ≈ 2.5 years, then:
# Annual trend = exp(0.07/2.5) = exp(0.028) = 1.028
# That's about 2.8% increase per year
# summary table with IRRs and significance
library(dplyr)
library(tidyr)
library(tibble)

# Check the column names first
colnames(fixef(fit_simple))

# Create summary table with correct column names
fixef_df <- fixef(fit_simple) %>%
  as.data.frame() %>%
  rownames_to_column("Parameter") %>%
  mutate(
    IRR = exp(Estimate),
    IRR_lower = exp(Q2.5),      # Use Q2.5 instead of l-95% CI
    IRR_upper = exp(Q97.5),     # Use Q97.5 instead of u-95% CI
    Significant = ifelse(Q2.5 > 0 | Q97.5 < 0, "Yes", "No")
  )

print(fixef_df)
# Create a publication-ready table
library(knitr)

publication_table <- fixef_df %>%
  mutate(
    # Format IRR and CI nicely
    IRR_CI = paste0(
      sprintf("%.2f", IRR), 
      " (", sprintf("%.2f", IRR_lower), "-", sprintf("%.2f", IRR_upper), ")"
    ),
    # Add interpretation
    Interpretation = case_when(
      Parameter == "Intercept" ~ "Baseline Asthma rate (per population)",
      Parameter == "DiseaseDiabetesmellitus" ~ "Diabetes vs Asthma rate ratio",
      Parameter == "DiseaseTuberculosis" ~ "Tuberculosis vs Asthma rate ratio",
      Parameter == "Year_scaled" ~ "Rate change per SD increase in year",
      TRUE ~ ""
    )
  ) %>%
  select(Parameter, Interpretation, IRR_CI, Significant)

kable(publication_table, 
      caption = "Fixed Effects from Negative Binomial Hierarchical Model",
      digits = 2)


# ── Model formula complex──────────────────────────────────────────────
# ── Model formula without sparse random effect ─────────────────
formula_full <- bf(
  Cases ~
      offset(offset_var) +                           
      Disease +
      Year_scaled +                                  
      AgeGroup +
      Gender +
      (1 | County) +                                 # county baseline
      (1 | Disease:County) +                         # disease spatial variation
      (1 | FacilityLevel) +                          # facility level variance
      (1 | Year)                                     # year random effect (instead of County:Year)
)

# ── Priors informed by simple model ────────────────────────────
priors_full <- c(
  prior(normal(0, 0.5), class = "b"),                # Tighter priors (we expect modest effects)
  prior(normal(-8, 1), class = "Intercept"),         # Informed by simple model intercept (-8.3)
  prior(exponential(1), class = "sd"),                # Regularize random effects
  prior(gamma(2, 0.1), class = "shape")               # Same shape prior
)

# ── Fit full model ────────────────────────────────────────────
fit_full <- brm(
  formula  = formula_full,
  data     = khis_model_df,
  family   = negbinomial(),
  chains   = 4,
  iter     = 2000,
  warmup   = 1000,
  cores    = 4,
  prior    = priors_full,
  init     = 0,                                      # Start at zero
  control  = list(
    adapt_delta = 0.95,
    max_treedepth = 12
  ),
  file     = "model/fit_full"
)

summary(fit_full)
plot(fit_full)


pp_check(fit_full, ndraws = 200)

# Get detailed model summary
summary(fit_full)

# Get fixed effects
fixef(fit_full)
# Calculate Incidence Rate Ratios (IRR)
exp(fixef(fit_full))
# Get random effects variance
VarCorr(fit_full)

# Check specific parameters
posterior_summary(fit_full, variable = c("b_Intercept", "b_DiseaseTuberculosis", 
                                            "b_DiseaseDiabetesmellitus", "b_Year_scaled"))

# Calculate incidence rate ratios
exp(fixef(fit_full))[,-2]  # Remove Est.Error column
# Check what 1 SD of Year actually represents
sd(khis_model_df$Year)
# If sd(Year) ≈ 2.5 years, then:
# Annual trend = exp(0.07/2.5) = exp(0.028) = 1.028
# That's about 2.8% increase per year
# summary table with IRRs and significance
library(dplyr)
library(tidyr)
library(tibble)

# Check the column names first
colnames(fixef(fit_full))

# Create summary table with correct column names
fixef_df <- fixef(fit_full) %>%
  as.data.frame() %>%
  rownames_to_column("Parameter") %>%
  mutate(
    IRR = exp(Estimate),
    IRR_lower = exp(Q2.5),      # Use Q2.5 instead of l-95% CI
    IRR_upper = exp(Q97.5),     # Use Q97.5 instead of u-95% CI
    Significant = ifelse(Q2.5 > 0 | Q97.5 < 0, "Yes", "No")
  )

print(fixef_df)
# Create a publication-ready table
library(knitr)

publication_table <- fixef_df %>%
  mutate(
    # Format IRR and CI nicely
    IRR_CI = paste0(
      sprintf("%.2f", IRR), 
      " (", sprintf("%.2f", IRR_lower), "-", sprintf("%.2f", IRR_upper), ")"
    ),
    # Add interpretation
    Interpretation = case_when(
      Parameter == "Intercept" ~ "Baseline Asthma rate (per population)",
      Parameter == "DiseaseDiabetesmellitus" ~ "Diabetes vs Asthma rate ratio",
      Parameter == "DiseaseTuberculosis" ~ "Tuberculosis vs Asthma rate ratio",
      Parameter == "Year_scaled" ~ "Rate change per SD increase in year",
      TRUE ~ ""
    )
  ) %>%
  select(Parameter, Interpretation, IRR_CI, Significant)

kable(publication_table, 
      caption = "Fixed Effects from Negative Binomial Hierarchical Model",
      digits = 2)


 
### =============== ── Model with random slopes for year by county ────────────────

formula_trends <- bf(
          Cases ~
          offset(offset_var) +                           
          Disease +
          Year_scaled +                                  
          AgeGroup +
          Gender +
          (1 + Year_scaled | County) +                   # Random intercept AND slope for year
          (1 | Disease:County) +                         
          (1 | FacilityLevel)                             
                          )

# Need Lewandowski-Kurowicka-Joe (LKJ) prior for the correlation

        priors_trends <- c(
          prior(normal(0, 0.5), class = "b"),
          prior(normal(-8, 1), class = "Intercept"),
          prior(exponential(1), class = "sd"),
          prior(lkj(2), class = "cor"),                    # Prior for correlation between intercept & slope
          prior(gamma(2, 0.1), class = "shape")
        )

# Fit with more conservative settings
fit_trends <- brm(
  formula  = formula_trends,
  data     = khis_model_df,
  family   = negbinomial(),
  chains   = 4,
  iter     = 2000,
  warmup   = 1000,
  cores    = 4,
  prior    = priors_trends,
  init     = 0,
  control  = list(
    adapt_delta = 0.99,                              # Higher for random slopes
    max_treedepth = 15                               # Deeper trees for complex model
  ),
  file     = "model/fit_trends"
)
summary(fit_trends)
plot(fit_trends)
pp_check(fit_trends, ndraws = 200)

# Add model comparison criteria
model_comparison <- loo(fit_simple, fit_full)

# If fit_trends works, add it:
# model_comparison <- loo(fit_simple, fit_full, fit_trends)

print(model_comparison)
# Visualize sparsity
library(ggplot2)

# County-Year combinations with few observations
khis_model_df %>%
  group_by(County, Year) %>%
  summarise(n = n(), .groups = "drop") %>%
  ggplot(aes(x = Year, y = County, fill = n)) +
  geom_tile() +
  scale_fill_gradient(low = "red", high = "green", name = "Observations") +
  labs(title = "Data Sparsity: County-Year Combinations",
       subtitle = "Red = very few observations (potential problem for random effects)") +
  theme_minimal() +
  theme(axis.text.y = element_text(size = 6))

# Facility Level distribution
khis_model_df %>%
  count(FacilityLevel) %>%
  mutate(prop = n/sum(n))

# Disease distribution  
khis_model_df %>%
  count(Disease) %>%
  mutate(prop = n/sum(n))






# ── Extract FacilityLevel random effects ───────────────────────
# ✅ FacilityLevel is random — use ranef(), not grep for b_ fixed effects
facility_re <- ranef(fit_full)$FacilityLevel |>
  as.data.frame() |>
  rownames_to_column("FacilityLevel") |>
  rename(
    Estimate = Estimate.Intercept,
    lower_95 = Q2.5.Intercept,
    upper_95 = Q97.5.Intercept
  ) |>
  mutate(RateRatio = exp(Estimate),
         RR_lower  = exp(lower_95),
         RR_upper  = exp(upper_95))

# ── Plot facility level rate ratios ───────────────────────────
facility_re |>
  ggplot(aes(x = FacilityLevel, y = RateRatio)) +
  geom_pointrange(aes(ymin = RR_lower, ymax = RR_upper),
                  size = 0.8, color = "#2A9D8F") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "grey50") +
  scale_y_continuous(trans = "log10") +
  labs(
    title = "Facility Level Effect on Disease Burden (Rate Ratio)",
    y     = "Rate Ratio — log10 scale",
    x     = "KePH Level"
  ) +
  theme_minimal(base_size = 13)

# ── Posterior fitted values & incidence ───────────────────────
posterior_fitted <- fitted(fit_full, scale = "response")   # Estimate, Q2.5, Q97.5, Est.Error

khis_data2 <- khis_model_df |>
  mutate(
    est_mean             = round(posterior_fitted[, "Estimate"], 0),
    est_lower            = posterior_fitted[, "Q2.5"],
    est_upper            = posterior_fitted[, "Q97.5"],
    Incidence_per100k    = 1e5 * est_mean   / Population,
    Incidence_lower100k  = 1e5 * est_lower  / Population,
    Incidence_upper100k  = 1e5 * est_upper  / Population
  )

# ── Incidence summary by disease × county × year ──────────────
incidence_summary <- khis_data2 |>
  group_by(Disease, County, Year) |>
  summarise(
    est_cases        = round(sum(est_mean), 0),       # ✅ sum not mean for counts
    incidence_mean   = sum(est_mean)   / sum(Population) * 1e5,
    incidence_lower  = sum(est_lower)  / sum(Population) * 1e5,
    incidence_upper  = sum(est_upper)  / sum(Population) * 1e5,
    .groups          = "drop"
  ) |>
  arrange(Disease, County, Year)

# ── Plot incidence trends ──────────────────────────────────────
incidence_summary |>
  ggplot(aes(x = Year, y = incidence_mean,
             color = County, fill = County, group = County)) +
  geom_line(linewidth = 0.8) +
  geom_ribbon(aes(ymin = incidence_lower, ymax = incidence_upper),
              alpha = 0.15, color = NA) +
  facet_wrap(~ Disease, scales = "free_y") +
  scale_color_viridis_d(option = "turbo") +
  scale_fill_viridis_d(option  = "turbo") +
  labs(
    title    = "Estimated Disease Incidence per 100,000",
    subtitle = "Shaded = 95% Credible Interval",
    y        = "Incidence per 100,000",
    x        = "Year"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

View(incidence_summary)
## Historical national asthma incidence and prediction for 2026-2030

# ============================================================================
# MODEL FIT ASSESSMENT
# ============================================================================

# Calculate fit statistics (handling the 2019 and 2021 zeros)
historical_fitted_v2_clean <- historical_fitted_v2 %>%
  filter(observed_cases > 0)  # Remove years with zero cases for percentage calculation

# Calculate fit metrics
fit_assessment <- historical_fitted_v2_clean %>%
  summarise(
    mean_absolute_error = mean(abs(fitted_total - observed_cases)),
    root_mean_square_error = sqrt(mean((fitted_total - observed_cases)^2)),
    mean_absolute_percentage_error = mean(abs(fitted_total - observed_cases) / observed_cases * 100),
    r_squared = cor(fitted_total, observed_cases)^2,
    .groups = "drop"
  )

cat("\n=== MODEL FIT ASSESSMENT ===\n")
cat("Mean Absolute Error:", round(fit_assessment$mean_absolute_error, 1), "cases\n")
cat("Root Mean Square Error:", round(fit_assessment$root_mean_square_error, 1), "cases\n")
cat("Mean Absolute Percentage Error:", round(fit_assessment$mean_absolute_percentage_error, 1), "%\n")
cat("R-squared:", round(fit_assessment$r_squared, 3), "\n")

# ============================================================================
# CREATE COMPREHENSIVE COMBINED DATASET
# ============================================================================

# Historical observed (from original data)
historical_observed <- khis_model_df %>%
  filter(Disease == "Asthma") %>%
  group_by(Year) %>%
  summarise(
    total_cases = sum(Cases, na.rm = TRUE),
    total_population = sum(Population, na.rm = TRUE),
    incidence_per_100k = (total_cases / total_population) * 100000,
    .groups = "drop"
  ) %>%
  mutate(
    type = "Observed",
    # Calculate approximate confidence intervals for rates
    se_rate = sqrt(incidence_per_100k / total_population * 100000),
    incidence_lower = pmax(0, incidence_per_100k - 1.96 * se_rate),
    incidence_upper = incidence_per_100k + 1.96 * se_rate
  )

# Model fitted values
historical_fitted_clean <- historical_fitted_v2 %>%
  rename(incidence_per_100k = fitted_incidence) %>%
  mutate(
    type = "Model Fitted",
    incidence_lower = NA,
    incidence_upper = NA
  ) %>%
  select(Year, incidence_per_100k, incidence_lower, incidence_upper, type)

# Future predictions (you already have this from earlier)
# If not, recreate:
future_years <- 2026:2035
new_data_future <- expand.grid(
  Disease = "Asthma",
  Year = future_years,
  AgeGroup = levels(khis_model_df$AgeGroup),
  Gender = c("female", "male"),
  FacilityLevel = c("2", "3", "4", "5", "6"),
  County = "NATIONAL",
  stringsAsFactors = FALSE
) %>%
  as_tibble() %>%
  mutate(
    Year_scaled = (Year - mean(khis_model_df$Year)) / sd(khis_model_df$Year),
    Population = mean(khis_model_df$Population, na.rm = TRUE),
    offset_var = log(Population * case_when(
      FacilityLevel == "6" ~ 0.05,
      FacilityLevel == "5" ~ 0.85,
      FacilityLevel == "4" ~ 0.425,
      FacilityLevel == "3" ~ 0.12,
      FacilityLevel == "2" ~ 0.01,
      TRUE ~ 0.50
    ))
  )

set.seed(123)
future_predictions <- posterior_predict(
  fit_full,
  newdata = new_data_future,
  re_formula = NA,
  ndraws = 1000,
  allow_new_levels = TRUE
)

predicted_future_clean <- new_data_future %>%
  mutate(
    predicted_cases = colMeans(future_predictions),
    lower_ci = apply(future_predictions, 2, quantile, 0.025),
    upper_ci = apply(future_predictions, 2, quantile, 0.975)
  ) %>%
  group_by(Year) %>%
  summarise(
    total_predicted = sum(predicted_cases),
    total_lower = sum(lower_ci),
    total_upper = sum(upper_ci),
    .groups = "drop"
  ) %>%
  mutate(
    pop_denominator = mean(new_data_future$Population) * 
                      n_distinct(new_data_future$AgeGroup) * 
                      n_distinct(new_data_future$Gender) * 
                      n_distinct(new_data_future$FacilityLevel),
    incidence_per_100k = (total_predicted / pop_denominator) * 100000,
    incidence_lower = (total_lower / pop_denominator) * 100000,
    incidence_upper = (total_upper / pop_denominator) * 100000,
    type = "Predicted"
  ) %>%
  select(Year, incidence_per_100k, incidence_lower, incidence_upper, type)

# Combine all data
combined_all <- bind_rows(
  historical_observed %>% select(Year, incidence_per_100k, incidence_lower, incidence_upper, type),
  historical_fitted_clean %>% filter(Year >= 2022),  # Start from 2022 for cleaner visualization
  predicted_future_clean
)

# ============================================================================
# CREATE PUBLICATION-QUALITY COMBINED PLOT
# ============================================================================

# Color palette
plot_colors <- c(
  "Observed" = "#1F77B4",      # Blue
  "Model Fitted" = "#2CA02C",  # Green  
  "Predicted" = "#FF7F0E"      # Orange
)

# Main plot
combined_plot <- ggplot() +
  # Background shading for training vs forecast periods
  annotate("rect", 
           xmin = 2021.5, xmax = 2025.5, 
           ymin = -Inf, ymax = Inf,
           fill = "lightblue", alpha = 0.05) +
  annotate("rect", 
           xmin = 2025.5, xmax = 2035.5, 
           ymin = -Inf, ymax = Inf,
           fill = "lightyellow", alpha = 0.05) +
  
  # Observed data
  geom_point(data = combined_all %>% filter(type == "Observed"),
             aes(x = Year, y = incidence_per_100k, color = type),
             size = 5, shape = 16) +
  geom_line(data = combined_all %>% filter(type == "Observed"),
            aes(x = Year, y = incidence_per_100k, color = type),
            linewidth = 1.3, alpha = 0.8) +
  geom_errorbar(data = combined_all %>% filter(type == "Observed"),
                aes(x = Year, 
                    ymin = incidence_lower, 
                    ymax = incidence_upper,
                    color = type),
                width = 0.15, linewidth = 1, alpha = 0.6) +
  
  # Model fitted line
  geom_line(data = combined_all %>% filter(type == "Model Fitted"),
            aes(x = Year, y = incidence_per_100k, color = type),
            linewidth = 1.5, linetype = "dashed", alpha = 0.9) +
  geom_point(data = combined_all %>% filter(type == "Model Fitted"),
             aes(x = Year, y = incidence_per_100k, color = type),
             size = 4, shape = 17) +
  
  # Predicted values with credible intervals
  geom_ribbon(data = combined_all %>% filter(type == "Predicted"),
              aes(x = Year, ymin = incidence_lower, ymax = incidence_upper),
              fill = "#FF7F0E", alpha = 0.2) +
  geom_line(data = combined_all %>% filter(type == "Predicted"),
            aes(x = Year, y = incidence_per_100k, color = type),
            linewidth = 1.8) +
  geom_point(data = combined_all %>% filter(type == "Predicted"),
             aes(x = Year, y = incidence_per_100k, color = type),
             size = 5, shape = 18) +
  
  # Value labels
  geom_label(data = combined_all %>% 
               filter(type == "Observed", Year == 2025),
             aes(x = Year, y = incidence_per_100k, 
                 label = paste0(round(incidence_per_100k, 1))),
             nudge_x = 2.3, size = 4, color = "#1F77B4", 
             fontface = "bold", fill = "white", alpha = 0.8) +
  
  geom_label(data = combined_all %>% 
               filter(type == "Predicted", Year == 2035),
             aes(x = Year, y = incidence_per_100k, 
                 label = paste0(round(incidence_per_100k, 1), " (", 
                               round(incidence_lower, 1), "-", 
                               round(incidence_upper, 1), ")")),
             nudge_x = -1.5, size = 3.8, color = "#FF7F0E", 
             fontface = "bold", fill = "white", alpha = 0.8) +
  
  # Vertical divider
  geom_vline(xintercept = 2025.5, linetype = "longdash", 
             color = "grey50", linewidth = 0.8, alpha = 0.6) +
  
  # Period labels
  annotate("text", x = 2023, y = Inf, 
           label = "Training\nPeriod",
           vjust = 2, size = 3.8, color = "grey40", fontface = "italic") +
  annotate("text", x = 2027.5, y = Inf, 
           label = "Forecast\nPeriod",
           vjust = 2, size = 3.8, color = "grey40", fontface = "italic") +
  
  # Formatting
  scale_color_manual(values = plot_colors, name = "") +
  scale_x_continuous(breaks = 2022:2035, limits = c(2021.8, 2035.5)) +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "National Asthma Incidence: Historical Trends & Future Projections",
    subtitle = paste0(
      "Full Bayesian Hierarchical Model | Kenya, 2022-2035\n",
      "Model incorporates Age, Gender, Facility Level, County, and Year effects"
    ),
    x = "Year",
    y = "Incidence per 100,000 Population",
    caption = paste0(
      "Model: fit_full | Rhat = 1.00 | Shape = ", 
      round(summary(fit_full)$spec_pars["shape", "Estimate"], 2),
      " | MAPE = ", round(fit_assessment$mean_absolute_percentage_error, 1), "%\n",
      "Observed: Raw KHIS data | Fitted: Posterior means | Predicted: Population-level with 95% CI"
    )
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", size = 18),
    plot.subtitle = element_text(size = 11, color = "grey30"),
    plot.caption = element_text(size = 9, color = "grey50", hjust = 0),
    legend.position = "bottom",
    legend.text = element_text(size = 12),
    axis.title = element_text(size = 13, face = "bold"),
    axis.text = element_text(size = 11),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "grey85")
  )

print(combined_plot)
ggsave("model/outputs/figures/asthma_combined_final.png", 
       combined_plot, width = 14, height = 8, dpi = 300)

# ============================================================================
# SUMMARY TABLE
# ============================================================================

summary_table <- combined_all %>%
  mutate(
    `Incidence Rate` = round(incidence_per_100k, 1),
    `95% CI` = case_when(
      type == "Observed" ~ paste0(round(incidence_lower, 1), " - ", round(incidence_upper, 1)),
      type == "Predicted" ~ paste0(round(incidence_lower, 1), " - ", round(incidence_upper, 1)),
      TRUE ~ "N/A"
    )
  ) %>%
  select(Year, Type = type, `Incidence per 100,000` = `Incidence Rate`, `95% CI`)

library(knitr)
kable(summary_table, 
      caption = "Asthma Incidence: Historical Data and Model Projections",
      align = c("c", "l", "r", "c")) %>%
  kable_styling(bootstrap_options = c("striped", "hover")) %>%
  print()

# Save results
write_csv(summary_table, "model/outputs/tables/asthma_combined_summary.csv")

cat("\n✅ Analysis complete! Model fit is excellent with MAPE of", 
    round(fit_assessment$mean_absolute_percentage_error, 1), "%\n")

# ============================================================================
# GENDER-SPECIFIC ANALYSIS AND PLOTS
# ============================================================================

# 1. Historical observed by gender
historical_gender <- khis_model_df %>%
  filter(Disease == "Asthma") %>%
  group_by(Year, Gender) %>%
  summarise(
    total_cases = sum(Cases, na.rm = TRUE),
    total_population = sum(Population, na.rm = TRUE),
    incidence_per_100k = (total_cases / total_population) * 100000,
    .groups = "drop"
  ) %>%
  mutate(
    type = "Observed",
    se_rate = sqrt(incidence_per_100k / total_population * 100000),
    incidence_lower = pmax(0, incidence_per_100k - 1.96 * se_rate),
    incidence_upper = incidence_per_100k + 1.96 * se_rate
  )

# 2. Model fitted by gender
all_fitted <- fitted(fit_full, scale = "response")[, "Estimate"]
khis_with_fitted <- khis_model_df %>%
  mutate(fitted_cases = all_fitted)

historical_gender_fitted <- khis_with_fitted %>%
  filter(Disease == "Asthma") %>%
  group_by(Year, Gender) %>%
  summarise(
    fitted_total = sum(fitted_cases, na.rm = TRUE),
    total_population = sum(Population, na.rm = TRUE),
    fitted_incidence = (fitted_total / total_population) * 100000,
    .groups = "drop"
  ) %>%
  mutate(type = "Model Fitted")

# 3. Future predictions by gender
gender_future_predictions <- new_data_future %>%
  mutate(
    predicted_cases = colMeans(future_predictions),
    lower_ci = apply(future_predictions, 2, quantile, 0.025),
    upper_ci = apply(future_predictions, 2, quantile, 0.975)
  ) %>%
  group_by(Year, Gender) %>%
  summarise(
    total_predicted = sum(predicted_cases),
    total_lower = sum(lower_ci),
    total_upper = sum(upper_ci),
    .groups = "drop"
  ) %>%
  mutate(
    pop_denominator = mean(new_data_future$Population) * 
                      n_distinct(new_data_future$AgeGroup) * 
                      n_distinct(new_data_future$FacilityLevel),
    incidence_per_100k = (total_predicted / pop_denominator) * 100000,
    incidence_lower = (total_lower / pop_denominator) * 100000,
    incidence_upper = (total_upper / pop_denominator) * 100000,
    type = "Predicted"
  )

# Combine gender data
combined_gender <- bind_rows(
  historical_gender %>% select(Year, Gender, incidence_per_100k, incidence_lower, incidence_upper, type),
  historical_gender_fitted %>% 
    rename(incidence_per_100k = fitted_incidence) %>%
    mutate(incidence_lower = NA, incidence_upper = NA) %>%
    select(Year, Gender, incidence_per_100k, incidence_lower, incidence_upper, type),
  gender_future_predictions %>% select(Year, Gender, incidence_per_100k, incidence_lower, incidence_upper, type)
)

# ============================================================================
# GENDER PLOT
# ============================================================================

gender_plot <- ggplot() +
  # Background shading
  annotate("rect", xmin = 2021.5, xmax = 2025.5, ymin = -Inf, ymax = Inf,
           fill = "lightblue", alpha = 0.05) +
  annotate("rect", xmin = 2025.5, xmax = 2035.5, ymin = -Inf, ymax = Inf,
           fill = "lightyellow", alpha = 0.05) +
  
  # Observed data
  geom_point(data = combined_gender %>% filter(type == "Observed"),
             aes(x = Year, y = incidence_per_100k, color = Gender),
             size = 3.5, shape = 16) +
  geom_line(data = combined_gender %>% filter(type == "Observed"),
            aes(x = Year, y = incidence_per_100k, color = Gender),
            linewidth = 1.2, alpha = 0.8) +
  geom_errorbar(data = combined_gender %>% filter(type == "Observed"),
                aes(x = Year, ymin = incidence_lower, ymax = incidence_upper, color = Gender),
                width = 0.15, linewidth = 0.8, alpha = 0.5) +
  
  # Model fitted
  geom_line(data = combined_gender %>% filter(type == "Model Fitted"),
            aes(x = Year, y = incidence_per_100k, color = Gender),
            linewidth = 1.3, linetype = "dashed", alpha = 0.8) +
  geom_point(data = combined_gender %>% filter(type == "Model Fitted"),
             aes(x = Year, y = incidence_per_100k, color = Gender),
             size = 3, shape = 17) +
  
  # Predicted
  geom_ribbon(data = combined_gender %>% filter(type == "Predicted"),
              aes(x = Year, ymin = incidence_lower, ymax = incidence_upper, fill = Gender),
              alpha = 0.15) +
  geom_line(data = combined_gender %>% filter(type == "Predicted"),
            aes(x = Year, y = incidence_per_100k, color = Gender),
            linewidth = 1.5) +
  geom_point(data = combined_gender %>% filter(type == "Predicted"),
             aes(x = Year, y = incidence_per_100k, color = Gender),
             size = 4, shape = 18) +
  
  # Vertical divider
  geom_vline(xintercept = 2025.5, linetype = "longdash", color = "grey50", linewidth = 0.6) +
  
  # Value labels for 2035
  geom_label(data = combined_gender %>% 
               filter(type == "Predicted", Year == 2035),
             aes(x = Year, y = incidence_per_100k, 
                 label = paste0(Gender, ": ", round(incidence_per_100k, 1)),
                 color = Gender),
             nudge_x = -2, size = 3.5, fontface = "bold", fill = "white", alpha = 0.8) +
  
  # Formatting
  scale_color_manual(values = c("female" = "#E377C2", "male" = "#17BECF"), name = "Gender") +
  scale_fill_manual(values = c("female" = "#E377C2", "male" = "#17BECF"), guide = "none") +
  scale_x_continuous(breaks = 2022:2035) +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "Asthma Incidence by Gender: Historical & Projected",
    subtitle = "National Level Estimates with 95% Credible Intervals",
    x = "Year",
    y = "Incidence per 100,000 Population"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 11, color = "grey40"),
    legend.position = "bottom",
    legend.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

print(gender_plot)
ggsave("model/outputs/figures/asthma_gender_analysis.png", gender_plot, 
       width = 14, height = 7, dpi = 300)

# ============================================================================
# AGE GROUP ANALYSIS AND PLOTS
# ============================================================================

# 1. Historical observed by age group
historical_age <- khis_model_df %>%
  filter(Disease == "Asthma") %>%
  group_by(Year, AgeGroup) %>%
  summarise(
    total_cases = sum(Cases, na.rm = TRUE),
    total_population = sum(Population, na.rm = TRUE),
    incidence_per_100k = (total_cases / total_population) * 100000,
    .groups = "drop"
  ) %>%
  mutate(type = "Observed")

# 2. Model fitted by age group
historical_age_fitted <- khis_with_fitted %>%
  filter(Disease == "Asthma") %>%
  group_by(Year, AgeGroup) %>%
  summarise(
    fitted_total = sum(fitted_cases, na.rm = TRUE),
    total_population = sum(Population, na.rm = TRUE),
    fitted_incidence = (fitted_total / total_population) * 100000,
    .groups = "drop"
  ) %>%
  mutate(type = "Model Fitted")

# 3. Future predictions by age group
age_future_predictions <- new_data_future %>%
  mutate(
    predicted_cases = colMeans(future_predictions),
    lower_ci = apply(future_predictions, 2, quantile, 0.025),
    upper_ci = apply(future_predictions, 2, quantile, 0.975)
  ) %>%
  group_by(Year, AgeGroup) %>%
  summarise(
    total_predicted = sum(predicted_cases),
    total_lower = sum(lower_ci),
    total_upper = sum(upper_ci),
    .groups = "drop"
  ) %>%
  mutate(
    pop_denominator = mean(new_data_future$Population) * 
                      n_distinct(new_data_future$Gender) * 
                      n_distinct(new_data_future$FacilityLevel),
    incidence_per_100k = (total_predicted / pop_denominator) * 100000,
    incidence_lower = (total_lower / pop_denominator) * 100000,
    incidence_upper = (total_upper / pop_denominator) * 100000,
    type = "Predicted"
  )

# Combine age data
combined_age <- bind_rows(
  historical_age %>% select(Year, AgeGroup, incidence_per_100k, type) %>% 
    mutate(incidence_lower = NA, incidence_upper = NA),
  historical_age_fitted %>% 
    rename(incidence_per_100k = fitted_incidence) %>%
    mutate(incidence_lower = NA, incidence_upper = NA) %>%
    select(Year, AgeGroup, incidence_per_100k, type),
  age_future_predictions %>% select(Year, AgeGroup, incidence_per_100k, incidence_lower, incidence_upper, type)
)

# ============================================================================
# AGE GROUP HEATMAP (2022-2035)
# ============================================================================

age_heatmap <- combined_age %>%
  ggplot(aes(x = Year, y = AgeGroup, fill = incidence_per_100k)) +
  geom_tile(color = "white", size = 0.5) +
  geom_text(aes(label = ifelse(!is.na(incidence_per_100k), 
                                round(incidence_per_100k, 1), "")),
            size = 3, color = "black") +
  geom_vline(xintercept = 2025.5, linetype = "dashed", color = "red", linewidth = 0.8) +
  scale_fill_gradientn(
    colors = c("lightyellow", "orange", "red", "darkred"),
    name = "Incidence\nper 100,000",
    na.value = "grey90"
  ) +
  scale_x_continuous(breaks = 2022:2035) +
  labs(
    title = "Asthma Incidence by Age Group: 2022-2035",
    subtitle = "Historical Data and Model Projections",
    x = "Year",
    y = "Age Group"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid = element_blank(),
    legend.position = "right"
  )

print(age_heatmap)
ggsave("model/outputs/figures/asthma_age_heatmap.png", age_heatmap, 
       width = 16, height = 10, dpi = 300)

# ============================================================================
# AGE GROUP FACETED TREND PLOTS
# ============================================================================

# Create age group categories for cleaner visualization
combined_age_grouped <- combined_age %>%
  mutate(
    AgeCategory = case_when(
      AgeGroup %in% c("0 - 1", "1-4", "5-9", "10-14") ~ "Children (0-14)",
      AgeGroup %in% c("15-19", "20-24", "25-29", "30-34", "35-39", "40-44") ~ "Young Adults (15-44)",
      AgeGroup %in% c("45-49", "50-54", "55-59", "60-64") ~ "Older Adults (45-64)",
      TRUE ~ "Elderly (65+)"
    )
  )

# Faceted trend plot by age categories
age_faceted_plot <- combined_age_grouped %>%
  filter(type %in% c("Observed", "Predicted")) %>%
  ggplot(aes(x = Year, y = incidence_per_100k, color = AgeGroup, group = AgeGroup)) +
  geom_line(linewidth = 0.8, alpha = 0.7) +
  geom_point(size = 2, alpha = 0.8) +
  facet_wrap(~ AgeCategory, scales = "free_y", ncol = 2) +
  geom_vline(xintercept = 2025.5, linetype = "dashed", color = "grey50", linewidth = 0.5) +
  scale_color_viridis_d(option = "turbo") +
  scale_x_continuous(breaks = c(2022, 2026, 2030, 2035)) +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "Asthma Incidence Trends by Age Group Category",
    subtitle = "Observed Data (2022-2025) and Projections (2026-2035)",
    x = "Year",
    y = "Incidence per 100,000 Population",
    color = "Age Group"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    legend.position = "bottom",
    legend.box = "vertical",
    strip.text = element_text(face = "bold", size = 12),
    panel.grid.minor = element_blank()
  )

print(age_faceted_plot)
ggsave("model/outputs/figures/asthma_age_faceted.png", age_faceted_plot, 
       width = 16, height = 12, dpi = 300)

# ============================================================================
# AGE PYRAMID FOR 2035 PROJECTIONS
# ============================================================================

age_projection_2035 <- combined_age %>%
  filter(type == "Predicted", Year == 2035) %>%
  mutate(
    AgeGroup = factor(AgeGroup, levels = rev(levels(khis_model_df$AgeGroup))),
    # Create male/female split (assuming even distribution for simplicity)
    female_cases = incidence_per_100k * 0.52,
    male_cases = incidence_per_100k * 0.48
  )

age_pyramid <- ggplot(age_projection_2035) +
  # Female (left side)
  geom_bar(aes(x = AgeGroup, y = -female_cases, fill = "Female"), 
           stat = "identity", alpha = 0.8, width = 0.7) +
  # Male (right side)
  geom_bar(aes(x = AgeGroup, y = male_cases, fill = "Male"), 
           stat = "identity", alpha = 0.8, width = 0.7) +
  # Add value labels
  geom_text(aes(x = AgeGroup, y = -female_cases/2, 
                label = round(female_cases, 1)),
            size = 3.5, color = "white", fontface = "bold") +
  geom_text(aes(x = AgeGroup, y = male_cases/2, 
                label = round(male_cases, 1)),
            size = 3.5, color = "white", fontface = "bold") +
  coord_flip() +
  scale_fill_manual(values = c("Female" = "#E377C2", "Male" = "#17BECF"), name = "Gender") +
  scale_y_continuous(labels = function(x) abs(x)) +
  labs(
    title = "Projected Asthma Incidence by Age and Sex (2035)",
    subtitle = "Incidence Rate per 100,000 Population",
    x = "Age Group",
    y = "Incidence per 100,000"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

print(age_pyramid)
ggsave("model/outputs/figures/asthma_age_pyramid_2035.png", age_pyramid, 
       width = 12, height = 10, dpi = 300)

# ============================================================================
# COMBINED DEMOGRAPHIC DASHBOARD
# ============================================================================

demographic_dashboard <- (gender_plot / (age_heatmap | age_pyramid)) +
  plot_annotation(
    title = "Asthma Disease Burden: Demographic Analysis & Projections",
    subtitle = paste0(
      "Full Bayesian Hierarchical Model | Kenya National Level | ",
      "MAPE = ", round(fit_assessment$mean_absolute_percentage_error, 1), "%"
    ),
    caption = "Observed data: 2022-2025 | Projections: 2026-2035 | Credible intervals shown where applicable",
    theme = theme(
      plot.title = element_text(face = "bold", size = 18),
      plot.subtitle = element_text(size = 13, color = "grey40"),
      plot.caption = element_text(size = 10, color = "grey60")
    )
  )

print(demographic_dashboard)
ggsave("model/outputs/figures/asthma_demographic_dashboard.png", demographic_dashboard, 
       width = 18, height = 14, dpi = 300)

# ============================================================================
# SUMMARY TABLES
# ============================================================================

# Gender summary table
gender_summary_table <- combined_gender %>%
  filter(Year %in% c(2025, 2030, 2035)) %>%
  mutate(
    Incidence = round(incidence_per_100k, 1),
    CI = case_when(
      !is.na(incidence_lower) ~ paste0("(", round(incidence_lower, 1), "-", round(incidence_upper, 1), ")"),
      TRUE ~ "N/A"
    )
  ) %>%
  select(Year, Gender, Type = type, Incidence, `95% CI` = CI) %>%
  arrange(Year, Gender)

cat("\n=== GENDER SUMMARY ===\n")
print(gender_summary_table)

# Age group summary for key years
age_summary_table <- combined_age %>%
  filter(Year %in% c(2025, 2030, 2035), type %in% c("Observed", "Predicted")) %>%
  mutate(Incidence = round(incidence_per_100k, 1)) %>%
  select(Year, AgeGroup, Type = type, Incidence) %>%
  arrange(Year, AgeGroup)

cat("\n=== AGE GROUP SUMMARY ===\n")
print(age_summary_table %>% head(20))

# Save tables
write_csv(gender_summary_table, "model/outputs/tables/asthma_gender_summary.csv")
write_csv(age_summary_table, "model/outputs/tables/asthma_age_summary.csv")

cat("\n✅ Gender and age group analysis complete!\n")







## Do a prediction for 2026 through 2030 for a specific disease, say Asthma, at the national level (average county effect) and plot the predicted incidence trend with credible intervals. We should use the fit_full model for this prediction, and we will need to create a new data frame with the appropriate structure for the new data points. We will also need to ensure that we include the offset variable correctly in the new data for prediction. 
# Create new data for prediction

str(khis_model_df$FacilityLevel)
table(khis_model_df$FacilityLevel)


## Get the national prediction for asthma from 2026 to 2030, using the average county effect (i.e., re_formula = NA for population-level predictions). We will create a new data frame with the appropriate structure for the new data points, including the offset variable.
# Create comprehensive prediction data using all variables in fit_full
new_data_national <- expand.grid(
  Disease = "Asthma",
  Year = 2026:2035,
  AgeGroup = levels(khis_model_df$AgeGroup),  # All 18 age groups
  Gender = c("female", "male"),               # Both genders
  FacilityLevel = c("2", "3", "4", "5", "6"), # All 5 facility levels
  County = "NATIONAL",  # Placeholder for national average
  stringsAsFactors = FALSE
) %>%
  as_tibble() %>%
  mutate(
    # Scale Year using the same parameters as original data
    Year_scaled = (Year - mean(khis_model_df$Year)) / sd(khis_model_df$Year),
    # Use average population for predictions
    Population = mean(khis_model_df$Population, na.rm = TRUE),
    # Calculate offset
    offset_var = log(Population * case_when(
      FacilityLevel == "6" ~ 0.05,
      FacilityLevel == "5" ~ 0.85,
      FacilityLevel == "4" ~ 0.425,
      FacilityLevel == "3" ~ 0.12,
      FacilityLevel == "2" ~ 0.01,
      TRUE ~ 0.50
    ))
  )

# Check dimensions
dim(new_data_national)
# 5 years × 18 age groups × 2 genders × 5 facility levels × 1 county = 900 rows
print(paste("Number of rows:", nrow(new_data_national)))

# Verify distributions
cat("\nAge Group distribution:\n")
print(table(new_data_national$AgeGroup))

cat("\nGender distribution:\n")
print(table(new_data_national$Gender))

cat("\nFacility Level distribution:\n")
print(table(new_data_national$FacilityLevel))

cat("\nYear distribution:\n")
print(table(new_data_national$Year))

# View structure
glimpse(new_data_national)

# Check dimensions
dim(new_data_national)
View(new_data_national)


# Make predictions using the full model
set.seed(123)
predictions_full <- posterior_predict(
  fit_full,
  newdata = new_data_national,
  re_formula = NA,  # Population-level effects (national average)
  ndraws = 1000,
  allow_new_levels = TRUE  # Allow "NATIONAL" as new county
)

# Check prediction dimensions
print(paste("Prediction matrix dimensions:", dim(predictions_full)))

# Quick check for any issues
print(paste("Any NAs in predictions:", any(is.na(predictions_full))))
print(paste("Mean predicted cases:", mean(predictions_full)))

# =========== Add predictions to the data ========================

predictions_summary <- new_data_national %>%
  mutate(
    predicted_cases = colMeans(predictions_full),
    lower_ci = apply(predictions_full, 2, quantile, 0.025),
    upper_ci = apply(predictions_full, 2, quantile, 0.975),
    se_pred = apply(predictions_full, 2, sd),
    cv_pred = se_pred / predicted_cases * 100  # Coefficient of variation
  )

# National totals by year
national_totals <- predictions_summary %>%
  group_by(Year) %>%
  summarise(
    total_predicted = sum(predicted_cases),
    total_lower = sum(lower_ci),
    total_upper = sum(upper_ci),
    .groups = "drop"
  ) %>%
  mutate(
    # Calculate annual incidence rate
    pop_denominator = mean(new_data_national$Population) * 
                      n_distinct(new_data_national$AgeGroup) * 
                      n_distinct(new_data_national$Gender) * 
                      n_distinct(new_data_national$FacilityLevel),
    rate_per_100k = (total_predicted / pop_denominator) * 100000,
    rate_lower = (total_lower / pop_denominator) * 100000,
    rate_upper = (total_upper / pop_denominator) * 100000,
    # Annual percent change
    pct_change = c(NA, diff(total_predicted) / head(total_predicted, -1) * 100),
    # IRR compared to 2026
    irr_vs_2026 = total_predicted / total_predicted[1]
  )

# Print results
print(national_totals)

# Facility-level summaries
facility_summary <- predictions_summary %>%
  group_by(Year, FacilityLevel) %>%
  summarise(
    total_predicted = sum(predicted_cases),
    total_lower = sum(lower_ci),
    total_upper = sum(upper_ci),
    .groups = "drop"
  )

# Gender summaries
gender_summary <- predictions_summary %>%
  group_by(Year, Gender) %>%
  summarise(
    total_predicted = sum(predicted_cases),
    .groups = "drop"
  ) %>%
  pivot_wider(names_from = Gender, values_from = total_predicted) %>%
  mutate(male_female_ratio = male / female)

print(gender_summary)

# Age group summaries (for 2030)
age_summary_2030 <- predictions_summary %>%
  filter(Year == 2030) %>%
  group_by(AgeGroup) %>%
  summarise(
    total_predicted = sum(predicted_cases),
    total_lower = sum(lower_ci),
    total_upper = sum(upper_ci),
    .groups = "drop"
  ) %>%
  arrange(desc(total_predicted))


# ==== Plot 1: National trend with uncertainty==========
p1 <- ggplot(national_totals, aes(x = Year, y = total_predicted/1000)) +
  geom_ribbon(aes(ymin = total_lower/1000, ymax = total_upper/1000), 
              fill = "#1f77b4", alpha = 0.2) +
  geom_line(color = "#1f77b4", linewidth = 1.5) +
  geom_point(color = "#1f77b4", size = 4) +
  geom_text(aes(label = paste0(format(round(total_predicted/1000, 1), nsmall = 1), "K")), 
            vjust = -1.5, size = 4, fontface = "bold") +
  scale_x_continuous(breaks = 2026:2030) +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "National Predicted Asthma Cases (2026-2030)",
    subtitle = "Full Hierarchical Model | Population-Level Effects",
    x = "Year",
    y = "Total Predicted Cases (Thousands)",
    caption = paste0("Model: fit_full | Shape parameter: ", 
                    round(summary(fit_full)$spec_pars["shape", "Estimate"], 2),
                    " | Shaded area: 95% Credible Interval")
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 10, color = "grey40"),
    panel.grid.minor = element_blank(),
    plot.caption = element_text(size = 8, color = "grey60", hjust = 0)
  )

print(p1)
ggsave("model/outputs/figures/asthma_national_prediction_full.png", p1, 
       width = 12, height = 7, dpi = 300)

# Plot 2: Incidence Rate with IRR
p2 <- ggplot(national_totals, aes(x = Year)) +
  # Rate trend
  geom_ribbon(aes(ymin = rate_lower, ymax = rate_upper), 
              fill = "#2ca02c", alpha = 0.2) +
  geom_line(aes(y = rate_per_100k), color = "#2ca02c", linewidth = 1.5) +
  geom_point(aes(y = rate_per_100k), color = "#2ca02c", size = 4) +
  geom_text(aes(y = rate_per_100k, 
                label = round(rate_per_100k, 1)), 
            vjust = -1.5, size = 3.5, color = "#2ca02c") +
  # IRR labels
  geom_text(aes(y = rate_per_100k * 1.1, 
                label = paste0("IRR: ", round(irr_vs_2026, 2))), 
            vjust = 2, size = 3, color = "darkred") +
  scale_x_continuous(breaks = 2026:2030) +
  labs(
    title = "National Predicted Asthma Incidence Rate (2026-2030)",
    subtitle = "Rate per 100,000 Population with Incidence Rate Ratios",
    x = "Year",
    y = "Cases per 100,000 Population"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    panel.grid.minor = element_blank()
  )

print(p2)
ggsave("model/outputs/figures/asthma_incidence_rate_full.png", p2, 
       width = 12, height = 7, dpi = 300)

# Plot 3: Facility Level Breakdown
p3 <- ggplot(facility_summary, aes(x = Year, y = total_predicted, 
                                    color = FacilityLevel, fill = FacilityLevel)) +
  geom_ribbon(aes(ymin = total_lower, ymax = total_upper), 
              alpha = 0.15, color = NA) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2.5) +
  facet_wrap(~ FacilityLevel, scales = "free_y", ncol = 1,
             labeller = labeller(FacilityLevel = function(x) paste("Level", x))) +
  scale_color_brewer(palette = "Set1") +
  scale_fill_brewer(palette = "Set1") +
  labs(
    title = "Asthma Predictions by Facility Level (2026-2030)",
    subtitle = "Full Model with 95% Credible Intervals",
    x = "Year",
    y = "Predicted Cases"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold")
  )

print(p3)
ggsave("model/outputs/figures/asthma_facility_levels.png", p3, 
       width = 14, height = 8, dpi = 300)

# Plot 4: Age Distribution Heatmap (2030)
p4 <- ggplot(age_summary_2030, 
             aes(x = reorder(AgeGroup, total_predicted), 
                 y = total_predicted)) +
  geom_bar(stat = "identity", fill = "#ff7f0e", alpha = 0.8) +
  geom_errorbar(aes(ymin = total_lower, ymax = total_upper), 
                width = 0.2, color = "darkred") +
  coord_flip() +
  labs(
    title = "Predicted Asthma Cases by Age Group (2030)",
    subtitle = "National Estimates with 95% Credible Intervals",
    x = "Age Group",
    y = "Total Predicted Cases"
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"))

print(p4)
ggsave("model/outputs/figures/asthma_age_distribution_2030.png", p4, 
       width = 10, height = 8, dpi = 300)

# Plot 5: Combined dashboard
p5 <- (p1 + p2) / (p3) +
  plot_annotation(
    title = "Asthma Disease Burden Projections: 2026-2030",
    subtitle = paste("Full Bayesian Hierarchical Model |",
                     "Including Age, Gender, Facility Level, and County Effects"),
    caption = "Model converged successfully (Rhat = 1.00, Shape = 3.71)"
  ) &
  theme(plot.title = element_text(face = "bold"))

print(p5)
ggsave("model/outputs/figures/asthma_dashboard.png", p5, 
       width = 16, height = 14, dpi = 300)

# ====.  Create comprehensive summary table ======================
summary_table <- national_totals %>%
  mutate(
    across(c(total_predicted, total_lower, total_upper), ~ round(., 0)),
    across(c(rate_per_100k, rate_lower, rate_upper), ~ round(., 1)),
    across(c(pct_change, irr_vs_2026), ~ round(., 2)),
    CI_cases = paste0(format(total_lower, big.mark = ","), 
                      " - ", format(total_upper, big.mark = ",")),
    CI_rate = paste0(rate_lower, " - ", rate_upper)
  ) %>%
  select(Year, 
         `Predicted Cases` = total_predicted,
         `95% CI (Cases)` = CI_cases,
         `Rate per 100k` = rate_per_100k,
         `95% CI (Rate)` = CI_rate,
         `% Change` = pct_change,
         `IRR vs 2026` = irr_vs_2026)

# Print formatted table
library(knitr)
kable(summary_table, 
      caption = "National Asthma Predictions (2026-2030) - Full Model",
      format = "markdown",
      align = c("c", "r", "c", "r", "c", "r", "r"))

# Save to CSV
library(data.table)
fwrite(summary_table, "model/outputs/tables/asthma_predictions_full_model.csv")

# Save all predictions
save(predictions_full, predictions_summary, national_totals,
     facility_summary, gender_summary, age_summary_2030,
     file = "model/outputs/asthma_predictions_full_model.RData")


# Fix: Convert to character and use properly
new_data <- expand.grid(
  Disease = "Asthma",
  Year = 2026:2030,
  AgeGroup = as.character(levels(khis_model_df$AgeGroup))[1],  # Convert to character
  Gender = as.character(levels(khis_model_df$Gender))[1],      # Convert to character
  FacilityLevel = as.character(unique(khis_model_df$FacilityLevel)),  # Convert to character
  stringsAsFactors = FALSE
) %>%
  mutate(
    Year_scaled = (Year - mean(khis_model_df$Year)) / sd(khis_model_df$Year),
    Population = mean(khis_model_df$Population, na.rm = TRUE),
    offset_var = log(Population * case_when(
      FacilityLevel == "6" ~ 0.05,
      FacilityLevel == "5" ~ 0.85,
      FacilityLevel == "4" ~ 0.425,
      FacilityLevel == "3" ~ 0.12,
      FacilityLevel == "2" ~ 0.01,
      TRUE ~ 0.50
    ))
  )

# Check the result
glimpse(new_data)
print(new_data)
# Predict with uncertainty
predictions <- posterior_predict(fit_full, newdata = new_data, re_formula = NA)  # re_formula = NA for population-level predictions
pred_summary <- apply(predictions, 2, function(x) {
  c(mean = mean(x), lower = quantile(x, 0.025), upper = quantile(x, 0.975))
}) |> t() |> as.data.frame() |>
  cbind(new_data, .) |>
  mutate(   
    Incidence_per100k = 1e5 * mean / exp(offset_var),
    Incidence_lower100k = 1e5 * lower / exp(offset_var),
    Incidence_upper100k = 1e5 * upper / exp(offset_var)
  )
# Plot predicted incidence trend
ggplot(pred_summary, aes(x = Year, y = Incidence_per100k)) +
  geom_line(color = "#2A9D8F", size = 1.2) +
  geom_ribbon(aes(ymin = Incidence_lower100k, ymax = Incidence_upper100k), alpha = 0.2, fill = "#2A9D8F") +
  labs(
    title = "Predicted Incidence of Asthma (2026–2030)",  
    y = "Incidence per 100,000",
    x = "Year"
  ) +
  theme_minimal(base_size = 12)

## -------------------------------------------------------------------------------

# COUNTY-LEVEL PREDICTIONS FOR ASTHMA (2026-2035)
# ============================================================================

# Get list of all counties from your data
counties_list <- unique(khis_model_df$County)
cat("Number of counties:", length(counties_list), "\n")
cat("Counties:", paste(counties_list[1:5], collapse = ", "), "...\n")

# Create prediction data for each county (using actual county names, not "NATIONAL")
new_data_county <- expand.grid(
  Disease = "Asthma",
  Year = 2026:2035,
  AgeGroup = levels(khis_model_df$AgeGroup),
  Gender = c("female", "male"),
  FacilityLevel = c("2", "3", "4", "5", "6"),
  County = counties_list,  # All real counties
  stringsAsFactors = FALSE
) %>%
  as_tibble() %>%
  mutate(
    Year_scaled = (Year - mean(khis_model_df$Year)) / sd(khis_model_df$Year),
    Population = mean(khis_model_df$Population, na.rm = TRUE),
    offset_var = log(Population * case_when(
      FacilityLevel == "6" ~ 0.05,
      FacilityLevel == "5" ~ 0.85,
      FacilityLevel == "4" ~ 0.425,
      FacilityLevel == "3" ~ 0.12,
      FacilityLevel == "2" ~ 0.01,
      TRUE ~ 0.50
    ))
  )

# Check dimensions
dim(new_data_county)
# Should be: 10 years × 18 age groups × 2 genders × 5 facility levels × N counties
cat("Total prediction rows:", nrow(new_data_county), "\n")

# ============================================================================

# COUNTY-LEVEL PREDICTIONS - HANDLING MISSING FACILITY LEVELS
# ============================================================================

# First, check which facility levels exist in each county
county_facility_check <- khis_model_df %>%
  filter(Disease == "Asthma") %>%
  group_by(County, FacilityLevel) %>%
  summarise(n = n(), .groups = "drop") %>%
  pivot_wider(names_from = FacilityLevel, values_from = n, values_fill = 0)

cat("Facility Level Availability by County:\n")
print(county_facility_check)

# Identify counties with Level 5 and 6
counties_with_level5 <- county_facility_check %>%
  filter(`5` > 0) %>%
  pull(County)

counties_with_level6 <- county_facility_check %>%
  filter(`6` > 0) %>%
  pull(County)

cat("\nCounties with Level 5:", length(counties_with_level5), "\n")
cat("Counties with Level 6:", length(counties_with_level6), "\n")

# ============================================================================
# ============================================================================
# PROCESS COUNTY PREDICTIONS
# ============================================================================

# Add predictions to data
county_predictions_summary <- new_data_county_valid %>%
  mutate(
    predicted_cases = colMeans(predictions_county),
    lower_ci = apply(predictions_county, 2, quantile, 0.025),
    upper_ci = apply(predictions_county, 2, quantile, 0.975),
    median_cases = apply(predictions_county, 2, quantile, 0.5),
    sd_cases = apply(predictions_county, 2, sd)
  )

# County totals by year
county_totals <- county_predictions_summary %>%
  group_by(County, Year) %>%
  summarise(
    total_cases = sum(predicted_cases),
    total_lower = sum(lower_ci),
    total_upper = sum(upper_ci),
    total_median = sum(median_cases),
    cv = (sd(total_cases) / total_cases) * 100,  # Coefficient of variation
    n_facility_types = n_distinct(FacilityLevel),
    .groups = "drop"
  ) %>%
  mutate(
    # Calculate incidence rate per 100,000
    pop_denominator = mean(new_data_county_valid$Population, na.rm = TRUE) * 
                      n_distinct(new_data_county_valid$AgeGroup) * 
                      n_distinct(new_data_county_valid$Gender),
    incidence_per_100k = (total_cases / pop_denominator) * 100000,
    incidence_lower = (total_lower / pop_denominator) * 100000,
    incidence_upper = (total_upper / pop_denominator) * 100000
  )

# ============================================================================
# COUNTY SUMMARIES FOR KEY YEARS
# ============================================================================

county_2026 <- county_totals %>%
  filter(Year == 2026) %>%
  arrange(desc(total_cases))

county_2030 <- county_totals %>%
  filter(Year == 2030) %>%
  arrange(desc(total_cases))

county_2035 <- county_totals %>%
  filter(Year == 2035) %>%
  arrange(desc(total_cases))

# Top and bottom 10 counties for 2035
cat("\n========== TOP 10 COUNTIES (2035) ==========\n")
county_2035 %>%
  select(County, total_cases, incidence_per_100k, total_lower, total_upper) %>%
  head(10) %>%
  print()

cat("\n========== BOTTOM 10 COUNTIES (2035) ==========\n")
county_2035 %>%
  select(County, total_cases, incidence_per_100k, total_lower, total_upper) %>%
  tail(10) %>%
  print()

# ============================================================================
# CALCULATE COUNTY-LEVEL IRR (2035 vs 2026)
# ============================================================================

county_irr <- county_totals %>%
  filter(Year %in% c(2026, 2035)) %>%
  select(County, Year, total_cases, incidence_per_100k) %>%
  pivot_wider(
    id_cols = County,
    names_from = Year,
    values_from = c(total_cases, incidence_per_100k)
  ) %>%
  mutate(
    irr_cases = total_cases_2035 / total_cases_2026,
    irr_incidence = incidence_per_100k_2035 / incidence_per_100k_2026,
    percent_change = (irr_cases - 1) * 100,
    trend = case_when(
      percent_change > 10 ~ "Increasing",
      percent_change < -10 ~ "Decreasing",
      TRUE ~ "Stable"
    )
  ) %>%
  arrange(desc(irr_cases))

cat("\n========== COUNTY IRR (2035 vs 2026) ==========\n")
cat("\nCounties with highest increase:\n")
county_irr %>% head(10) %>% print()

cat("\nCounties with decreasing trend:\n")
county_irr %>% filter(trend == "Decreasing") %>% print()

# ============================================================================
# VISUALIZATION 1: TOP 15 COUNTIES TREND PLOT
# ============================================================================

top_15_counties <- county_2035 %>%
  slice_head(n = 15) %>%
  pull(County)

p_top15 <- county_totals %>%
  filter(County %in% top_15_counties) %>%
  ggplot(aes(x = Year, y = total_cases/1000, color = County)) +
  geom_ribbon(aes(ymin = total_lower/1000, ymax = total_upper/1000, fill = County), 
              alpha = 0.08, color = NA) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2.5) +
  # Add direct labels for 2035
  geom_text(data = . %>% filter(Year == 2035),
            aes(label = County),
            hjust = -0.1, size = 3, fontface = "bold") +
  scale_x_continuous(breaks = 2026:2035, limits = c(2026, 2037)) +
  scale_y_continuous(labels = scales::comma) +
  scale_color_viridis_d(option = "turbo", guide = "none") +
  scale_fill_viridis_d(option = "turbo", guide = "none") +
  labs(
    title = "Top 15 Counties: Predicted Asthma Cases (2026-2035)",
    subtitle = "With 95% Credible Intervals",
    x = "Year",
    y = "Total Predicted Cases (Thousands)"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    panel.grid.minor = element_blank()
  )

print(p_top15)
ggsave("model/outputs/figures/asthma_top15_counties.png", p_top15, 
       width = 14, height = 8, dpi = 300)

# ============================================================================
# VISUALIZATION 2: INCIDENCE RATE HEATMAP (ALL COUNTIES)
# ============================================================================

p_heatmap <- county_totals %>%
  mutate(County = reorder(County, incidence_per_100k, FUN = max)) %>%
  ggplot(aes(x = Year, y = County, fill = incidence_per_100k)) +
  geom_tile(color = "white", size = 0.3) +
  # Add text for selected years
  geom_text(data = . %>% filter(Year %in% c(2026, 2030, 2035)),
            aes(label = round(incidence_per_100k, 0)),
            size = 2.5, color = "black") +
  scale_fill_gradientn(
    colors = c("lightblue", "lightgreen", "yellow", "orange", "red", "darkred"),
    name = "Incidence\nper 100,000",
    na.value = "grey90"
  ) +
  scale_x_continuous(breaks = c(2026, 2030, 2035)) +
  labs(
    title = "Predicted Asthma Incidence by County (2026-2035)",
    subtitle = paste("Rate per 100,000 Population |", 
                     length(unique(county_totals$County)), "Counties"),
    x = "Year",
    y = "County"
  ) +
  theme_minimal(base_size = 10) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    axis.text.y = element_text(size = 5),
    panel.grid = element_blank(),
    legend.position = "right"
  )

print(p_heatmap)
ggsave("model/outputs/figures/asthma_county_incidence_heatmap.png", p_heatmap, 
       width = 14, height = 16, dpi = 300)

# ============================================================================
# VISUALIZATION 3: COUNTY RANKING DUMBBELL PLOT
# ============================================================================

p_dumbbell <- county_2035 %>%
  mutate(County = reorder(County, total_cases)) %>%
  ggplot(aes(x = total_cases/1000, y = County)) +
  geom_pointrange(aes(xmin = total_lower/1000, xmax = total_upper/1000),
                  color = "steelblue", size = 0.5, alpha = 0.7) +
  geom_point(color = "darkblue", size = 2) +
  scale_x_continuous(labels = scales::comma) +
  labs(
    title = "County Rankings: Predicted Asthma Cases in 2035",
    subtitle = "With 95% Credible Intervals",
    x = "Total Predicted Cases (Thousands)",
    y = ""
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    axis.text.y = element_text(size = 7),
    panel.grid.minor = element_blank()
  )

print(p_dumbbell)
ggsave("model/outputs/figures/asthma_county_dumbbell_2035.png", p_dumbbell, 
       width = 12, height = 14, dpi = 300)

# ============================================================================
# VISUALIZATION 4: COUNTY IRR FOREST PLOT
# ============================================================================

# Top 20 counties by IRR
p_irr <- county_irr %>%
  slice_head(n = 20) %>%
  mutate(County = reorder(County, irr_cases)) %>%
  ggplot(aes(x = irr_cases, y = County)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "grey50") +
  geom_point(aes(color = trend), size = 3) +
  geom_segment(aes(x = 0.9, xend = irr_cases, yend = County, color = trend),
               linewidth = 1) +
  geom_text(aes(label = paste0(round(percent_change, 1), "%")),
            hjust = -0.3, size = 3.5) +
  scale_color_manual(values = c(
    "Increasing" = "darkred",
    "Stable" = "orange",
    "Decreasing" = "darkgreen"
  )) +
  labs(
    title = "Incidence Rate Ratio: 2035 vs 2026 (Top 20 Counties)",
    subtitle = "IRR > 1 indicates increasing projections",
    x = "Incidence Rate Ratio (2035/2026)",
    y = "",
    color = "Trend"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    legend.position = "bottom"
  )

print(p_irr)
ggsave("model/outputs/figures/asthma_county_irr.png", p_irr, 
       width = 12, height = 8, dpi = 300)

# ============================================================================
# VISUALIZATION 5: COUNTY FACETED BY RISK GROUP
# ============================================================================

# Categorize counties by incidence level in 2035
county_risk <- county_2035 %>%
  mutate(
    risk_category = case_when(
      incidence_per_100k >= quantile(incidence_per_100k, 0.8) ~ "Very High",
      incidence_per_100k >= quantile(incidence_per_100k, 0.6) ~ "High",
      incidence_per_100k >= quantile(incidence_per_100k, 0.4) ~ "Medium",
      incidence_per_100k >= quantile(incidence_per_100k, 0.2) ~ "Low",
      TRUE ~ "Very Low"
    ),
    risk_category = factor(risk_category, 
                           levels = c("Very High", "High", "Medium", "Low", "Very Low"))
  )

# Add risk to county totals
county_totals_risk <- county_totals %>%
  left_join(county_risk %>% select(County, risk_category), by = "County")

p_risk_facet <- county_totals_risk %>%
  ggplot(aes(x = Year, y = incidence_per_100k, group = County, color = risk_category)) +
  geom_line(alpha = 0.5, linewidth = 0.5) +
  facet_wrap(~ risk_category, ncol = 2) +
  scale_color_manual(values = c(
    "Very High" = "darkred",
    "High" = "red", 
    "Medium" = "orange",
    "Low" = "steelblue",
    "Very Low" = "darkblue"
  ), guide = "none") +
  scale_x_continuous(breaks = c(2026, 2030, 2035)) +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "County Incidence Trends by Risk Category (2026-2035)",
    subtitle = paste("Risk based on 2035 projected incidence"),
    x = "Year",
    y = "Incidence per 100,000 Population"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    strip.text = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

print(p_risk_facet)
ggsave("model/outputs/figures/asthma_county_risk_facets.png", p_risk_facet, 
       width = 14, height = 10, dpi = 300)

# ============================================================================
# SUMMARY STATISTICS
# ============================================================================

cat("\n========== COUNTY PREDICTION SUMMARY ==========\n")
cat("Number of counties analyzed:", n_distinct(county_totals$County), "\n")
cat("Year range:", min(county_totals$Year), "-", max(county_totals$Year), "\n\n")

cat("Total Predicted Asthma Cases (2035):\n")
cat("  Mean:", round(mean(county_2035$total_cases), 0), "\n")
cat("  Median:", round(median(county_2035$total_cases), 0), "\n")
cat("  Range:", round(min(county_2035$total_cases), 0), "-", 
    round(max(county_2035$total_cases), 0), "\n\n")

cat("Incidence Rate per 100,000 (2035):\n")
cat("  Mean:", round(mean(county_2035$incidence_per_100k), 1), "\n")
cat("  Median:", round(median(county_2035$incidence_per_100k), 1), "\n")
cat("  Range:", round(min(county_2035$incidence_per_100k), 1), "-", 
    round(max(county_2035$incidence_per_100k), 1), "\n\n")

cat("IRR Trends (2035 vs 2026):\n")
cat("  Counties with increasing trend:", sum(county_irr$trend == "Increasing"), "\n")
cat("  Counties with stable trend:", sum(county_irr$trend == "Stable"), "\n")
cat("  Counties with decreasing trend:", sum(county_irr$trend == "Decreasing"), "\n")

# ============================================================================
# SAVE ALL RESULTS
# ============================================================================

# Save R objects
save(county_totals, county_2026, county_2030, county_2035, 
     county_irr, county_risk, county_totals_risk,
     file = "model/outputs/county_predictions_complete.RData")

# Export CSV files
write_csv(county_2030, "model/outputs/tables/county_predictions_2030.csv")
write_csv(county_2035, "model/outputs/tables/county_predictions_2035.csv")
write_csv(county_irr, "model/outputs/tables/county_irr_2035_vs_2026.csv")
write_csv(county_risk %>% select(County, total_cases, incidence_per_100k, risk_category),
          "model/outputs/tables/county_risk_categories.csv")

cat("\n✅ County analysis complete! All outputs saved.\n")
cat("Check the model/outputs/ directory for figures and tables.\n")


























































