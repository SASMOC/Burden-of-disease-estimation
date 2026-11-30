## HIV new diagnoses & incidence by year x county / subcounty / ward x sex x age category
## Numerator : new HIV diagnoses (date_confirmed_clean year) from hiv_latest.csv
## Denominator: county population (population_with_projections) -> rates at county level only
##              (no subcounty/ward population exists in the project; counts only there)
library(data.table)

base <- "."
out  <- file.path(base, "HIV_data", "incidence_outputs"); dir.create(out, showWarnings = FALSE)
norm <- function(x) trimws(gsub("[^a-z0-9 ]", "", gsub("\\s+", " ", tolower(x))))
age_cat <- function(a) cut(a, c(-Inf, 14, 24, 34, 49, Inf),
                           labels = c("0-14", "15-24", "25-34", "35-49", "50+"))

## ---- cases
h <- fread(file.path(base, "HIV_data/hiv_latest.csv"),
           select = c("unique_id", "sex", "date_confirmed_clean", "age_at_confirmation",
                      "county", "sub_county", "facility_name"))
h <- unique(h, by = "unique_id")
h[, year := year(as.Date(date_confirmed_clean))]
h <- h[year %in% 2010:2025 & !is.na(age_at_confirmation) & sex %in% c("Male", "Female")]
h[, `:=`(age_cat = age_cat(age_at_confirmation), county = trimws(county))]

## ---- ward via KMHFL facility match (county + normalised name)
f <- fread(file.path(base, "operational_facilities.csv"))
f <- rbind(f[, .(county = County, fac = norm(Name),         ward = Ward)],
           f[, .(county = County, fac = norm(Officialname), ward = Ward)])
f <- unique(f[fac != "" & !is.na(ward)], by = c("county", "fac"))
f[, county := norm(county)]
h[, `:=`(fac = norm(facility_name), cty_n = norm(county))]
h <- merge(h, f, by.x = c("cty_n", "fac"), by.y = c("county", "fac"), all.x = TRUE)
cat("Ward match rate:", round(100 * mean(!is.na(h$ward)), 1), "%\n")

## ---- county population by year x sex x age category
p <- fread(file.path(base, "HIV_data/population_with_projections(2010_2025).csv"))
p[, ag := fcase(`Age Group` %in% c("0", "0-4", "1-4", "9-May", "5-9", "14-Oct", "10-14"), "0-14",
                `Age Group` %in% c("15-19", "20-24"), "15-24",
                `Age Group` %in% c("25-29", "30-34"), "25-34",
                `Age Group` %in% c("35-39", "40-44", "45-49"), "35-49",
                default = "50+")]
pop <- p[, .(pop = sum(Population)), by = .(county = County, year = Year, sex = Gender, age_cat = ag)]

## ---- tables
cnt <- function(by) h[, .(new_diagnoses = .N), by = by][order(year)]
by_county <- merge(cnt(c("year", "county", "sex", "age_cat")), pop,
                   by = c("year", "county", "sex", "age_cat"), all.x = TRUE)
by_county[, incidence_per_100k := round(1e5 * new_diagnoses / pop, 2)]
by_county_all <- merge(cnt(c("year", "county")),
                       pop[, .(pop = sum(pop)), by = .(county, year)], by = c("year", "county"), all.x = TRUE)
by_county_all[, incidence_per_100k := round(1e5 * new_diagnoses / pop, 2)]

fwrite(by_county,     file.path(out, "incidence_county_sex_age.csv"))
fwrite(by_county_all, file.path(out, "incidence_county_total.csv"))
fwrite(cnt(c("year", "county", "sub_county", "sex", "age_cat")), file.path(out, "diagnoses_subcounty_sex_age.csv"))
fwrite(cnt(c("year", "county", "ward", "sex", "age_cat"))[!is.na(ward)], file.path(out, "diagnoses_ward_sex_age.csv"))
print(by_county_all[year >= 2021][order(year, -incidence_per_100k)][, head(.SD, 5), by = year])
