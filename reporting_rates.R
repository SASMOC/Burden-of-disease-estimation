moh_744<-data.table::fread("MOH 744 OT reporting rates.csv")|>
  dplyr::select(
-organisationunitid ,                                                 
                                                 
-organisationunitcode,                                                
  -organisationunitdescription
  )|>
  mutate(
    county=gsub(" County","", organisationunitname)
  )|>
  dplyr::select(-organisationunitname)|>
  pivot_longer(
    cols = -county,
    values_to = "rate",
    names_to = "period"
  )|>
  mutate(    month = stringr::word(period, -2), 
             year  = as.numeric(stringr::word(period, -1))  
             )
## Get the reporting rate for the moh 744 summary tool
moh_744_rate<-moh_744|>
  filter(between(year,2022,2025))|>
  ## Filter 
  group_by(county, year)|>
  reframe(
    reporting_rate=mean(rate)
  )
## SAVE A
data.table::fwrite (moh_744_rate,"moh_744_rate.csv")
##

rr <- fread(  "Reporting rates 711,Mental health and MOH 750.csv",
              header = TRUE)

reporting_rate<-rr|>pivot_longer(
  cols = -c(county,dataname),
  values_to = "rate",
  names_to = 'year'
)|>
  filter(between(year,2022,2026))

