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
## Read the kidney sessions from the data

utilization_data<-readxl::read_excel("Aggregated_utilization_data_Jul2025-Jun2026-services.xlsx")
View(utilization_data)
## subset kidney disease data


utilization_data_kidney_disease<-utilization_data|>
  clean_names()|>
  filter(
    
    grepl("GB61",icd_code,
          
          ignore.case = TRUE)
  )|>
  filter(
    
    ## Filter hemodialysis, peritonial dialysis and renal transplant
    grepl("transplant|dialysis|Hemo dialysis|Peritoneal dialysis",  
          intervention_name,
      ignore.case = TRUE
  ))|>
  filter(
    ## filter out aki patients
    
    !intervention_name%in%c("Dialysis for acute kidney injury","Permanent dialysis catheter",
                            "Pre-transplant recipient evaluation"
                            )
      
  )|>
  mutate(
    ## Rename som disease
    intervention_name=case_when(intervention_name=="Insertion of Continuous Ambulatory Peritoneal Dialysis (CAPD) catheter"~"Peritoneal dialysis",TRUE~intervention_name)
    
  )|>
  group_by(intervention_name)|>
  summarise(
    total_cases=sum(number_of_unique_patients_receiving_intervention_12_month_period)
    
  )|>
  ungroup()|>
  mutate(
    proportion=total_cases/sum(total_cases)
  )
## How many went kidney transplant  

utilization_data_kidney_disease_transplant<-utilization_data|>
  clean_names()|>
  filter(
    
    grepl("GB61.3|gb61.4|gb61.5",icd_code,
          
          ignore.case = TRUE)
  )|>
  filter(
    
    ## Filter hemodialysis, peritonial dialysis and renal transplant
    grepl("transplant|dialysis|Hemo dialysis|Peritoneal dialysis",  
          intervention_name,
          ignore.case = TRUE
    ))|>
  filter(
    ## filter out aki patients
    
    !intervention_name%in%c("Dialysis for acute kidney injury","Permanent dialysis catheter",
                            "Pre-transplant recipient evaluation"
    )
    
  )|>
  mutate(
    ## Rename som disease
    intervention_name=case_when(intervention_name=="Insertion of Continuous Ambulatory Peritoneal Dialysis (CAPD) catheter"~"Peritoneal dialysis",TRUE~intervention_name)
    
  )|>
  group_by(intervention_name)|>
  summarise(
    total_cases=sum(number_of_unique_patients_receiving_intervention_12_month_period)
    
  )|>
  ungroup()|>
  mutate(
    proportion=total_cases/sum(total_cases)
  )

print(utilization_data_kidney_disease_transplant)


## Maternal disease


utilization_data_maternal_deliveries<-utilization_data|>
  filter(grepl("jb2",`ICD Code`,ignore.case = T)& `Intervention name`!="Post-partum Complications")|>
  clean_names()|>
    group_by(intervention_name)|>
  summarise(
    total_cases=sum(number_of_unique_patients_receiving_intervention_12_month_period)
    
  )|>
  ungroup()|>
  mutate(
    proportion=total_cases/sum(total_cases)
  )
