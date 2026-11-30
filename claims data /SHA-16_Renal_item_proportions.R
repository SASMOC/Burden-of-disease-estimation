suppressMessages({library(readxl); library(dplyr); library(tidyr)})
setwd("claims data ")
f <- "SHA-16_Renal_by_Intervention_County_Year_Gender_Age.xlsx"

long <- read_excel(f, "All (long format)") |>
  rename(code=`Intervention code`, band=`Age band`, claims=Claims, amt=`Approved amount (KES)`)
long$grp <- case_when(long$band %in% c("<1 year","1-4 years","5-9 years") ~ "c0_9",
                      long$band == "10-14 years" ~ "c10_14",
                      long$band == "Unknown" ~ "unk", TRUE ~ "a15p")
cl <- long |> group_by(code, Intervention=Intervention, grp) |> summarise(n=sum(claims), .groups="drop") |>
  pivot_wider(names_from=grp, values_from=n, values_fill=0)
for (v in c("c0_9","c10_14","a15p","unk")) if (!v %in% names(cl)) cl[[v]] <- 0
cl <- cl |> mutate(total=c0_9+c10_14+a15p+unk, known=total-unk,
  # child <13 = 0-9 + 3/5 of 10-14 band (ages 10,11,12; assumes uniform ages within band); adult = 13+
  child_lt13 = c0_9 + 0.6*c10_14,
  p_child = child_lt13/known, p_adult = 1-p_child,
  p_child_lt10 = c0_9/known, p_child_lt15 = (c0_9+c10_14)/known)

# Avg monthly beneficiaries: intervention-level "All counties / All" rows
am <- read_excel(f, "Avg monthly beneficiaries", skip=4, .name_repair="minimal")
am <- am[am$County %in% "All counties" & am$Gender %in% "All", ]
am <- am |> transmute(code=`Intervention code`, avg_ben=`All ages`,
  ben_child = `<1 year`+`1-4 years`+`5-9 years`+0.6*`10-14 years`,
  p_child_ben = ben_child/(`All ages`-Unknown))
summ <- read_excel(f, "Summary", skip=3) |> filter(!is.na(Intervention)) |>
  transmute(code=`Intervention code`, uniq_ben=`Unique beneficiaries`)
src <- cl |> left_join(am, by="code") |> left_join(summ, by="code")
print(as.data.frame(src |> mutate(across(where(is.numeric), ~round(.,4)))), width=250)

g <- function(code, col) src[[col]][src$code==code]
# HD vs PD modality share among dialysis patients, by avg monthly beneficiaries (HD = 001+002, PD = 004)
hd_ben <- g("SHA-16-001","avg_ben")+g("SHA-16-002","avg_ben"); pd_ben <- g("SHA-16-004","avg_ben")
p_pd <- pd_ben/(hd_ben+pd_ben); p_hd <- 1-p_pd
# AKI child share
aki_c <- g("SHA-16-007","p_child")
# Initiation vs monthly HD labs: unique HD patients ever / HD beneficiary-months
hd_months <- g("SHA-16-001","avg_ben")*23
p_init <- g("SHA-16-001","uniq_ben")/hd_months

out <- tribble(~Item, ~Source, ~Proportion, ~Basis,
 "AKI Child (HD)","SHA-16-007", aki_c*p_hd, "child share of AKI claims x HD modality share",
 "AKI Adult (HD)","SHA-16-007", (1-aki_c)*p_hd, "adult share of AKI claims x HD modality share",
 "AKI Adult (PD)","SHA-16-007", (1-aki_c)*p_pd, "adult share of AKI claims x PD modality share",
 "AKI Child (PD)","SHA-16-007", aki_c*p_pd, "child share of AKI claims x PD modality share",
 "CKD Child HD - increase tariff","SHA-16-001", g("SHA-16-001","p_child"), "child share of HD claims",
 "HD Catheter Insertion (temporary)- Adult","SHA-16-006", g("SHA-16-006","p_adult"), "adult share of vascular access claims",
 "HD Catheter Insertion (temporary)- Child","SHA-16-006", g("SHA-16-006","p_child"), "child share of vascular access claims",
 "HD Catheter removal Child","none", NA, "no removal claims in SHA-16",
 "HD Permanent Catheter Insertion Adult","SHA-16-003", g("SHA-16-003","p_adult"), "adult share of permanent catheter claims",
 "HD Permanent Catheter Insertion Child","SHA-16-003", g("SHA-16-003","p_child"), "child share of permanent catheter claims",
 "HD Permanent Catheter Removal Adult","none", NA, "no removal claims in SHA-16",
 "HD Temporarily Catheter removal - Child","none", NA, "no removal claims in SHA-16",
 "Increase Number of Covered Dialysis Sessions to Three Per Week (for only paediatrics)","SHA-16-001", g("SHA-16-001","p_child"), "child share of HD claims",
 "Initiation Haemodialysis Labs only","SHA-16-001", p_init, "unique HD patients / HD beneficiary-months",
 "Kidney Donation Surgery (nephrectomy) - Laparoscopic","SHA-16-010", NA, "lap vs open not recorded; adult nephrectomy share shown in Note",
 "Kidney Donation Surgery (nephrectomy) - Open","SHA-16-010", NA, "lap vs open not recorded; adult nephrectomy share shown in Note",
 "Kidney transplant - living donor evaluation","none", NA, "only recipient evaluation is coded (SHA-16-008)",
 "Kidney transplant - Pediatric Transplant","SHA-16-009", g("SHA-16-009","p_child"), "child share of transplant claims",
 "Kidney transplant - recipient evaluation","SHA-16-008", 1, "whole of SHA-16-008",
 "Kidney transplant - recipient surgery - High Mismatch (HLA 0-2/6)","SHA-16-009", NA, "HLA match not recorded",
 "Kidney transplant - recipient surgery - Highly Immunized (PRA>50%)","SHA-16-009", NA, "PRA not recorded",
 "Kidney transplant - recipient surgery - perfect match","SHA-16-009", NA, "HLA match not recorded",
 "Monthly Haemodialysis Labs only","SHA-16-001", 1-p_init, "HD beneficiary-months not initiating",
 "PD Adult (maintenance)","SHA-16-004", g("SHA-16-004","p_adult"), "adult share of PD claims",
 "PD catheter insertion  (Adult)","SHA-16-005", g("SHA-16-005","p_adult"), "adult share of CAPD catheter claims",
 "PD catheter insertion (Child)","SHA-16-005", g("SHA-16-005","p_child"), "child share of CAPD catheter claims",
 "PD Catheter Removal","none", NA, "no removal claims in SHA-16",
 "PD Child (maintenance)","SHA-16-004", g("SHA-16-004","p_child"), "child share of PD claims",
 "Post-Kidney Donation Follow-Up (Donor)","none", NA, "donor follow-up not coded",
 "Post-Kidney Transplant Follow-Up (recipient)","SHA-16-011", 1, "whole of SHA-16-011 (post RRT)")
out <- out |> left_join(src |> select(Source=code, src_claims=total, child_lt10=p_child_lt10, child_lt15=p_child_lt15, p_child_ben), by="Source")
cat("\nHD share", round(p_hd,4), " PD share", round(p_pd,4), " AKI child", round(aki_c,4), " init", round(p_init,4),
    "\nnephrectomy adult share", round(g("SHA-16-010","p_adult"),4), "\n")
print(as.data.frame(out |> mutate(across(where(is.numeric), ~round(.,4))) |> select(-Basis)), width=250)
saveRDS(list(src=src,out=out,p_hd=p_hd,p_pd=p_pd), file.path(tempdir(), "res.rds"))

# ---- export ----
library(writexl)
note <- data.frame(Note=c(
 "Source: SHA-16_Renal_by_Intervention_County_Year_Gender_Age.xlsx, sheet 'All (long format)' (claims) and 'Avg monthly beneficiaries' (All counties/All rows). Admissions 01 Oct 2024 - 07 Sep 2026, all claim statuses.",
 "Proportion = share of the mapped SHA-16 intervention's claims belonging to the item. Child = under 13 = ages 0-9 + 3/5 of the 10-14 band (ages 10-12); adult = 13 and above (assumes ages evenly spread in the band). Unknown age excluded from denominator.",
 "child_lt10 / child_lt15 columns give the bounds if the 10-14 band were wholly adult or wholly child.",
 "AKI HD/PD split: SHA-16-007 does not record modality, so the HD vs PD share among dialysis patients (avg monthly beneficiaries: HD 001+002 = 8,655.9; PD 004 = 32.4 -> PD 0.37%) is applied.",
 "Initiation HD labs: 22,197 unique HD patients / (8,483 avg monthly HD patients x 23 months = 195,109 patient-months) = 11.4%; Monthly labs = remainder. Overstates initiation because patients already on HD in Oct 2024 count as 'new'.",
 "NA = not identifiable in the claims: catheter removals, lap vs open nephrectomy, HLA/PRA match class, living-donor evaluation, donor follow-up. Simple nephrectomy (SHA-16-010) adult share (see Source by age) is, the upper bound on donor nephrectomies.",
 "Paediatric transplant = 0: all 80 SHA-16-009 transplant claims are age 20+ (unaffected by the child cut-off)."))
write_xlsx(list(Proportions=out, `Source by age`=src, Notes=note),
  "SHA-16_Renal_item_proportions.xlsx")

# ================= Target population =================
src <- r$src; p_pd <- r$p_pd; p_hd <- r$p_hd
months <- as.numeric(as.Date("2026-09-07")-as.Date("2024-10-01")+1)/(365.25/12)   # 23.2 months
g <- function(code, col) src[[col]][src$code==code]
yr  <- function(code) g(code,"uniq_ben")*12/months      # unique people per year
pc  <- function(code) g(code,"p_child_ben")             # child (<13) share of people
avg <- function(code) g(code,"avg_ben")                 # avg patients per month
inc_hd <- (g("SHA-16-001","uniq_ben")-avg("SHA-16-001"))*12/months
tp <- tribble(~Item, ~Target, ~Unit, ~Derivation,
 "AKI Child (HD)", yr("SHA-16-007")*pc("SHA-16-007")*p_hd, "people/yr", "AKI people/yr x child share x HD share",
 "AKI Adult (HD)", yr("SHA-16-007")*(1-pc("SHA-16-007"))*p_hd, "people/yr", "AKI people/yr x adult share x HD share",
 "AKI Adult (PD)", yr("SHA-16-007")*(1-pc("SHA-16-007"))*p_pd, "people/yr", "AKI people/yr x adult share x PD share",
 "AKI Child (PD)", yr("SHA-16-007")*pc("SHA-16-007")*p_pd, "people/yr", "AKI people/yr x child share x PD share",
 "CKD Child HD - increase tariff", avg("SHA-16-001")*pc("SHA-16-001"), "patients/month", "avg HD patients/month x child share",
 "HD Catheter Insertion (temporary)- Adult", yr("SHA-16-006")*(1-pc("SHA-16-006")), "people/yr", "vascular access people/yr x adult share",
 "HD Catheter Insertion (temporary)- Child", yr("SHA-16-006")*pc("SHA-16-006"), "people/yr", "vascular access people/yr x child share",
 "HD Catheter removal Child", yr("SHA-16-006")*pc("SHA-16-006"), "people/yr", "ASSUMED = child temporary insertions",
 "HD Permanent Catheter Insertion Adult", yr("SHA-16-003")*(1-pc("SHA-16-003")), "people/yr", "permanent catheter people/yr x adult share",
 "HD Permanent Catheter Insertion Child", yr("SHA-16-003")*pc("SHA-16-003"), "people/yr", "permanent catheter people/yr x child share",
 "HD Permanent Catheter Removal Adult", yr("SHA-16-003")*(1-pc("SHA-16-003")), "people/yr", "ASSUMED = adult permanent insertions (upper bound)",
 "HD Temporarily Catheter removal - Child", yr("SHA-16-006")*pc("SHA-16-006"), "people/yr", "ASSUMED = child temporary insertions",
 "Increase Number of Covered Dialysis Sessions to Three Per Week (for only paediatrics)", avg("SHA-16-001")*pc("SHA-16-001"), "patients/month", "avg HD patients/month x child share",
 "Initiation Haemodialysis Labs only", inc_hd, "people/yr", "(unique HD people - avg monthly HD patients) / 23.2 months x 12",
 "Kidney Donation Surgery (nephrectomy) - Laparoscopic", NA, "people/yr", "lap/open split unknown; total donors = transplants/yr",
 "Kidney Donation Surgery (nephrectomy) - Open", NA, "people/yr", "lap/open split unknown; total donors = transplants/yr",
 "Kidney transplant - living donor evaluation", yr("SHA-16-009"), "people/yr", "ASSUMED >= 1 donor evaluated per transplant",
 "Kidney transplant - Pediatric Transplant", yr("SHA-16-009")*pc("SHA-16-009"), "people/yr", "transplants/yr x child share (0 observed)",
 "Kidney transplant - recipient evaluation", yr("SHA-16-008"), "people/yr", "recipient evaluation people/yr",
 "Kidney transplant - recipient surgery - High Mismatch (HLA 0-2/6)", NA, "people/yr", "HLA split unknown; all categories sum to transplants/yr",
 "Kidney transplant - recipient surgery - Highly Immunized (PRA>50%)", NA, "people/yr", "PRA split unknown; all categories sum to transplants/yr",
 "Kidney transplant - recipient surgery - perfect match", NA, "people/yr", "HLA split unknown; all categories sum to transplants/yr",
 "Monthly Haemodialysis Labs only", avg("SHA-16-001"), "patients/month", "avg HD patients/month",
 "PD Adult (maintenance)", avg("SHA-16-004")*(1-pc("SHA-16-004")), "patients/month", "avg PD patients/month x adult share",
 "PD catheter insertion  (Adult)", yr("SHA-16-005")*(1-pc("SHA-16-005")), "people/yr", "CAPD catheter people/yr x adult share",
 "PD catheter insertion (Child)", yr("SHA-16-005")*pc("SHA-16-005"), "people/yr", "CAPD catheter people/yr x child share",
 "PD Catheter Removal", yr("SHA-16-005"), "people/yr", "ASSUMED = PD catheter insertions (upper bound)",
 "PD Child (maintenance)", avg("SHA-16-004")*pc("SHA-16-004"), "patients/month", "avg PD patients/month x child share",
 "Post-Kidney Donation Follow-Up (Donor)", yr("SHA-16-009"), "people/yr", "ASSUMED = 1 living donor per transplant",
 "Post-Kidney Transplant Follow-Up (recipient)", avg("SHA-16-011"), "patients/month", "avg post-RRT patients/month")
cat("months", round(months,2), " transplants/yr", round(yr("SHA-16-009"),1), "\n")
print(src |> transmute(code, uniq_ben, per_yr=round(uniq_ben*12/months,1), avg_ben, p_child_ben=round(p_child_ben,4)) |> as.data.frame())
print(as.data.frame(tp |> mutate(Target=round(Target,1))), width=250)
saveRDS(tp, file.path(tempdir(), "tp.rds"))

# ---- export: add Target population sheet ----
# working directory was already set at the top of this script
library(readxl); f <- "SHA-16_Renal_item_proportions.xlsx"
sh <- lapply(setNames(c("Proportions","Source by age","Notes"),c("Proportions","Source by age","Notes")), \(s) read_excel(f, s))
sh$Notes <- rbind(sh$Notes, data.frame(Note=c(
 "Target population: one-off procedures/episodes = people per year = unique beneficiaries (Summary sheet) x 12 / 23.2 months (1 Oct 2024 - 7 Sep 2026); chronic items = average patients per month (Avg monthly beneficiaries sheet).",
 "Child (<13) share for target population uses people, not claims: average monthly beneficiaries aged 0-9 + 3/5 of 10-14, over all with known age.",
 "Initiation HD labs = (22,197 unique HD people - 8,483 assumed already on HD at start) x 12/23.2 = 7,085 new patients/yr; upper bound if nobody was on HD at start = 11,467/yr.",
 "Removals, donor evaluation and donor follow-up have no claim codes; values marked ASSUMED are set equal to the matching insertions or to transplants (41.3/yr, one living donor per transplant).")))
write_xlsx(c(list(`Target population`=tp), sh), f)
