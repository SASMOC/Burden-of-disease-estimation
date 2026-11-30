# =============================================================================
# SURGICAL INTERVENTIONS - BAYESIAN TARGET POPULATION (INLA, BYM2)
# =============================================================================
# Seventh estimate alongside the six methods in
# Surgical_Interventions_Target_Population_6Methods.R, following the model
# specification in Bayesian_code.R:
#   cases_adjusted ~ age_group + year_factor + f(idx, model = "bym2")
#   family = "nbinomial", offset = log(population)
#   PC priors: prec pc.prec(0.76, 0.01), phi pc(0.5, 0.5); vague fixed effects.
#
# DATA (per intervention): tracker Morbidity records 2022-2025 whose Final_Code
#   starts with a listed ICD-11 code (same matching as the 6-method script),
#   adjusted for reporting with the M1 facility weights (cases / weight, as in
#   M1), aggregated to county x age band x year on the full grid (zero cells
#   included). Population from the CEMA warehouse population table.
# OUTPUT: posterior mean and 95% credible interval of the national annual
#   target population (sum of fitted counts over all cells, per posterior
#   sample, / 4 years), and the same per 100,000.
# Interventions with identical ICD-11 code sets are fitted once.
# =============================================================================

rm(list = ls()); gc()
suppressMessages({
  library(tidyverse); library(readxl); library(data.table)
  library(INLA); library(sf); library(spdep)
})
options(scipen = 999, dplyr.summarise.inform = FALSE)
source("R/00_setup.R"); source("R/01_helpers.R"); source("R/04_load_reference.R")

YEARS    <- 2022:2025
N_SAMP   <- 1000
MIN_CASES <- 20                     # fewer tracker cases than this -> not modelled
STAMP    <- format(Sys.Date(), "%Y%m%d")
OUT_CSV  <- file.path("Outputs", paste0("Surgical_Interventions_Bayesian_Estimates_", STAMP, ".csv"))
ADJ_FILE <- "Cache/county_gadm41.adj"
set.seed(23)

ckey <- function(x) str_to_lower(str_replace_all(x, "[^A-Za-z]", ""))
age_band <- function(a) case_when(
  a %in% c("0 - 1", "1-4") ~ "00-04",
  a %in% c("5-9", "10-14") ~ "05-14",
  a %in% c("15-19", "20-24", "25-29") ~ "15-29",
  a %in% c("30-34", "35-39", "40-44") ~ "30-44",
  a %in% c("45-49", "50-54", "55-59") ~ "45-59",
  !is.na(a) ~ "60+")

# -----------------------------------------------------------------------------
# 1. Inputs
# -----------------------------------------------------------------------------
ref <- load_reference_data()
weightings <- ref$weightings
pop <- ref$pop_lookup |>
  filter(year_le %in% YEARS) |>
  mutate(age_band = age_band(age_group), ck = ckey(county)) |>
  filter(!is.na(age_band)) |>
  group_by(ck, Year = year_le, age_band) |>
  summarise(population = sum(pop, na.rm = TRUE), .groups = "drop")

# County graph from the GADM level-1 shapefile
shp <- st_read("kenya_shape_files/gadm41_KEN_1.shp", quiet = TRUE) |>
  mutate(ck = ckey(NAME_1), idx = row_number())
nb <- poly2nb(shp)
nb2INLA(ADJ_FILE, nb)
stopifnot(all(unique(pop$ck) %in% shp$ck))

map <- read_excel("exploded_surgeries_per_patient.xlsx", sheet = "unique_interventions",
                  range = cell_cols("A:F")) |>
  mutate(no = row_number()) |>
  rename(intervention = Intervention_name, icd = `ICD-11`)
code_list <- map |>
  filter(!is.na(icd), icd != "N/A") |>
  separate_rows(icd, sep = ";") |>
  mutate(icd = str_to_lower(str_trim(icd))) |>
  filter(icd != "") |>
  distinct(no, icd)
sets <- code_list |> group_by(no) |>
  summarise(set = paste(sort(unique(icd)), collapse = ";"), .groups = "drop")

# Tracker subset (built by Surgical_Conditions_Facility_Attendance.R)
sub <- readRDS("Cache/surgical_conditions_subset.rds") |>
  filter(!(`mode` %in% "Deaths")) |>
  left_join(weightings |> dplyr::select(county, `Keph level`, weights_by_facility),
            by = c("county", "keph_level_name" = "Keph level")) |>
  mutate(w_case = safe_div(1, weights_by_facility),     # M1 adjustment; 0 if no weight, as in M1
         ck = ckey(county), age_band = age_band(age_group)) |>
  filter(!is.na(ck), !is.na(age_band), ck %in% shp$ck)
uniq <- unique(sub$Final_Code)

grid <- expand_grid(ck = shp$ck, Year = YEARS, age_band = sort(unique(pop$age_band))) |>
  left_join(shp |> st_drop_geometry() |> dplyr::select(ck, idx), by = "ck") |>
  left_join(pop, by = c("ck", "Year", "age_band")) |>
  filter(!is.na(population), population > 0)

formula_bym <- cases_adjusted ~ age_band + year_factor +
  f(idx, model = "bym2", graph = ADJ_FILE, scale.model = TRUE,
    hyper = list(prec = list(prior = "pc.prec", param = c(0.76, 0.01)),
                 phi  = list(prior = "pc",      param = c(0.5, 0.5))))

fit_one <- function(codes) {
  fc  <- uniq[Reduce(`|`, lapply(codes, function(cd) startsWith(uniq, cd)))]
  rec <- sub |> filter(Final_Code %in% fc)
  if (nrow(rec) < MIN_CASES) return(tibble(status = paste0("Not modelled: <", MIN_CASES, " tracker cases"),
                                           n_cases = nrow(rec)))
  dat <- grid |>
    left_join(rec |> group_by(ck, Year, age_band) |> summarise(cases_adjusted = round(sum(w_case)), .groups = "drop"),
              by = c("ck", "Year", "age_band")) |>
    mutate(cases_adjusted = replace_na(cases_adjusted, 0),
           year_factor = factor(Year), log_pop = log(population))
  fit <- tryCatch(inla(formula_bym, family = "nbinomial", data = dat, offset = log_pop,
                       control.fixed = list(mean = 0, prec = 0.0001, mean.intercept = 0, prec.intercept = 0.0001),
                       control.predictor = list(compute = TRUE, link = 1),
                       control.compute = list(config = TRUE),
                       num.threads = "4:1", verbose = FALSE),
                  error = function(e) NULL)
  if (is.null(fit) || !is.null(fit$ok) && !fit$ok)
    return(tibble(status = "Model failed", n_cases = nrow(rec)))
  smp <- inla.posterior.sample(N_SAMP, fit, selection = list(Predictor = 0), num.threads = "4:1")
  tot <- vapply(smp, function(s) sum(exp(s$latent[, 1])), numeric(1)) / length(YEARS)
  tibble(status = "Modelled", n_cases = nrow(rec),
         observed_adjusted_per_year = sum(dat$cases_adjusted) / length(YEARS),
         Bayes_mean = mean(tot), Bayes_lower = unname(quantile(tot, 0.025)),
         Bayes_upper = unname(quantile(tot, 0.975)))
}

# -----------------------------------------------------------------------------
# 2. Fit once per distinct code set
# -----------------------------------------------------------------------------
uset <- unique(sets$set)
if (Sys.getenv("TEST") == "1") uset <- uset[c(24, 60, 300)]   # quick check
cat("[2] Distinct code sets to model:", length(uset), "\n")
res <- vector("list", length(uset))
t0 <- Sys.time()
for (i in seq_along(uset)) {
  res[[i]] <- fit_one(strsplit(uset[i], ";")[[1]]) |> mutate(set = uset[i])
  if (i %% 25 == 0) cat("   ...", i, "of", length(uset), "|",
                        round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), "min\n")
}
res <- bind_rows(res)

avg_pop <- grid |> group_by(Year) |> summarise(p = sum(population)) |> pull(p) |> mean()
out <- map |> dplyr::select(no, intervention) |>
  left_join(sets, by = "no") |>
  left_join(res, by = "set") |>
  mutate(status = if_else(is.na(set), "Not an intervention", status),
         across(c(observed_adjusted_per_year, Bayes_mean, Bayes_lower, Bayes_upper), ~ round(.x)),
         Bayes_per_100k = round(Bayes_mean / avg_pop * 1e5, 2),
         `Bayesian target pop/yr (95% CrI)` = if_else(
           status == "Modelled",
           paste0(format(Bayes_mean, big.mark = ",", trim = TRUE), " (", format(Bayes_lower, big.mark = ",", trim = TRUE), " - ",
                  format(Bayes_upper, big.mark = ",", trim = TRUE), ")"), status))
write_csv(out, OUT_CSV)
cat("[3] Modelled:", sum(out$status == "Modelled", na.rm = TRUE), "| saved", OUT_CSV, "\n")
