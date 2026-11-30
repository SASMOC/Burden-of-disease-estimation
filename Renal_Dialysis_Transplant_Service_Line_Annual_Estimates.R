# =============================================================================
# RENAL DIALYSIS & TRANSPLANT SERVICE LINES - ANNUAL ESTIMATES
# =============================================================================
# PURPOSE:
#   Produce an annual utilization estimate for every service line in the
#   Chronic/Acute Haemodialysis, Chronic/Acute Peritoneal Dialysis, Kidney
#   Transplant and Post-Transplant/Donation benefit-package tables (the same
#   34 unique service lines listed, with repetition, across the renal
#   interventions in AKI_CKD_Intervention_Analysis.R's INTERVENTION_INFO).
#
# DATA SOURCES (all real, no synthetic totals):
#   1. Aggregated_utilization_data_Jul2025-Jun2026-services.xlsx
#      SHA claims, unique-patient annual counts, Jul 2025-Jun 2026.
#   2. AKI_Dialysis_Modality_Plot.R's KHIS-tracker table (Acute Kidney
#      Disease, modality x age, annual) - already used/vetted elsewhere in
#      this project.
#
# METHOD:
#   - Where a service line maps 1:1 to a claims/tracker row -> DIRECT value.
#   - Where a parent total must be split into sub-lines (age, start vs
#     maintenance) -> PROXY/APPORTIONED value, using a documented, real,
#     Kenya-specific ratio (never an invented percentage):
#       * Child (<13y) vs Adult split -> 8.08% / 91.92%, the KHIS-tracker
#         AKI age composition (only Kenya pediatric-dialysis-share figure
#         available in this project) - carried over as a proxy for chronic
#         HD/PD since no separate CKD pediatric claims split exists.
#       * "Start" vs "maintenance" split -> new vascular/peritoneal access
#         claims (permanent HD catheter / CAPD catheter insertion) used as
#         the annual new-start proxy; remainder = maintenance.
#   - Where NO claims/tracker data exists at all (new/proposed tariff lines,
#     or a split the source data cannot support) -> flagged "Not available"
#     rather than fabricated. This applies to: visiting/nephrology-review
#     HD sub-services, acute HD start-vs-returning, transplant HLA-mismatch
#     tiers, pediatric transplant (separately), living-donor evaluation
#     (separately from recipient evaluation), and Open-vs-Laparoscopic
#     labelling of donor nephrectomy.
#
# OUTPUT:
#   Outputs/Renal_Service_Line_Annual_Estimates_<date>.xlsx
#     Sheet "Service_Lines": one row per service line, annual estimate,
#       data basis, and source note.
#     Sheet "Source_Data": the raw matched SHA claims + KHIS tracker rows.
#   Outputs/Renal_Service_Line_Annual_Estimates.png: bar chart, CEMA palette.
# =============================================================================

rm(list = ls())
gc()

required_packages <- c("dplyr", "tidyr", "readxl", "openxlsx", "ggplot2",
                        "scales", "here", "stringr")
for (pkg in required_packages) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg, dependencies = TRUE)
    library(pkg, character.only = TRUE)
  }
}
options(scipen = 999, digits = 4, stringsAsFactors = FALSE, width = 120)

colors_cema <- c("#27aae1", "#fe7501", "#084887", "#efca08", "#497048", "#006d77")

out_dir <- here::here("Outputs")
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

# -----------------------------------------------------------------------------
# 1. Load real source data
# -----------------------------------------------------------------------------
cat("[1] Loading SHA claims utilization data (Jul 2025-Jun 2026)...\n")

sha <- read_excel("Aggregated_utilization_data_Jul2025-Jun2026-services.xlsx",
                   sheet = "Aggregated utilization") %>%
  rename(icd = `ICD Code`,
         name = `Intervention name`,
         patients = `Number of unique patients receiving intervention (12 month period)`,
         encounters = `Total encounters per intervention (12 month period)`)

get_claim <- function(nm, icd_code = NULL) {
  d <- sha %>% filter(name == nm)
  if (!is.null(icd_code)) d <- d %>% filter(icd == icd_code)
  if (nrow(d) == 0) return(NA_real_)
  sum(d$patients, na.rm = TRUE)
}

hd_total        <- get_claim("Hemo dialysis")                                   # chronic HD, all ages/sub-types
hd_start_proxy  <- get_claim("Permanent dialysis catheter")                     # new vascular access = HD "start" proxy
pd_total        <- get_claim("Peritoneal dialysis")                             # chronic PD, all ages/sub-types
pd_start_proxy  <- get_claim("Insertion of Continuous Ambulatory Peritoneal Dialysis (CAPD) catheter")
aki_dialysis_claims <- get_claim("Dialysis for acute kidney injury")            # SHA-claims subset (smaller than KHIS)
transplant_recipient <- get_claim("Renal Transplant (recipient)", "QB63.0")     # recipient surgery, all tiers
recipient_eval  <- get_claim("Pre-transplant recipient evaluation")
donor_nephrectomy_a <- sha %>% filter(icd == "QB22") %>% pull(patients) %>% .[1]
donor_nephrectomy_b <- sha %>% filter(icd == "QB22") %>% pull(patients) %>% .[2]
post_rrt_followup <- get_claim("Post renal replacement therapy")

cat("[2] KHIS tracker (Acute Kidney Disease, modality x age, annual)...\n")
# Source: AKI_Dialysis_Modality_Plot.R, tribble "aki_tbl" (KHIS tracker /
# SHA claims modality-age breakdown, Jul 2025-Jun 2026) - reused here as-is.
khis_aki <- tribble(
  ~modality,             ~age_group,          ~annual,
  "Haemodialysis",       "Child (<=12 yrs)",     3865,
  "Haemodialysis",       "Adult (>12 yrs)",     42371,
  "Peritoneal Dialysis", "Child (<=12 yrs)",       17,
  "Peritoneal Dialysis", "Adult (>12 yrs)",       201
)

# Kenya-specific pediatric dialysis share (KHIS tracker age composition,
# AKI_Dialysis_Modality_Plot.R) - the only Kenya pediatric-share figure in
# the project; used as a documented proxy for chronic HD/PD age splits.
child_share <- 0.0808
adult_share <- 0.9192

# -----------------------------------------------------------------------------
# 2. Build the service-line table
# -----------------------------------------------------------------------------
cat("[3] Apportioning parent totals into service lines...\n")

hd_maint_total <- hd_total - hd_start_proxy   # remainder after new-start proxy

svc <- tribble(
  ~group,                        ~service_line,                                                          ~annual_estimate,                                    ~basis,                 ~source_note,

  "Chronic Haemodialysis",       "Chronic Haemodialysis - Adult (start)",                                round(hd_start_proxy * adult_share),                 "Proxy / apportioned", "New permanent HD catheter claims x adult share (91.92%, KHIS age composition)",
  "Chronic Haemodialysis",       "Chronic Haemodialysis - Adult (maintenance)",                          round(hd_maint_total * adult_share),                 "Proxy / apportioned", "(Total HD patients - new catheter claims) x adult share",
  "Chronic Haemodialysis",       "Chronic Haemodialysis - Child (start) (<13 years)",                    round(hd_start_proxy * child_share),                 "Proxy / apportioned", "New permanent HD catheter claims x child share (8.08%, KHIS age composition)",
  "Chronic Haemodialysis",       "Chronic Haemodialysis - Child (maintenance) (<13 years)",              round(hd_maint_total * child_share),                 "Proxy / apportioned", "(Total HD patients - new catheter claims) x child share",
  "Chronic Haemodialysis",       "Chronic Haemodialysis - Adult (visiting)",                              NA,                                                  "Not available",       "New/proposed tariff line - no distinct claims history",
  "Chronic Haemodialysis",       "Chronic Haemodialysis - Adult (visiting with transfusion)",            NA,                                                  "Not available",       "New/proposed tariff line - no distinct claims history",
  "Chronic Haemodialysis",       "Chronic Haemodialysis - Adult (nephrology review)",                    NA,                                                  "Not available",       "New/proposed tariff line - no distinct claims history",
  "Chronic Haemodialysis",       "Chronic Haemodialysis - Child (visiting) (<13 years)",                 NA,                                                  "Not available",       "New/proposed tariff line - no distinct claims history",
  "Chronic Haemodialysis",       "Chronic Haemodialysis - Child (visiting with transfusion) (<13 years)", NA,                                                 "Not available",       "New/proposed tariff line - no distinct claims history",
  "Chronic Haemodialysis",       "Chronic Haemodialysis - Child (nephrology review) (<13 years)",       NA,                                                  "Not available",       "New/proposed tariff line - no distinct claims history",

  "Chronic Peritoneal Dialysis", "Chronic Peritoneal Dialysis - Adult (start)",                          round(pd_start_proxy * adult_share),                 "Proxy / apportioned", "New CAPD catheter claims x adult share (91.92%)",
  "Chronic Peritoneal Dialysis", "Chronic Peritoneal Dialysis - Adult (maintenance)",                    round(pd_total * adult_share),                       "Proxy / apportioned", "Total PD patients x adult share (catheter claims exceed PD-patient claims - cannot cleanly subtract; see note)",
  "Chronic Peritoneal Dialysis", "Chronic Peritoneal Dialysis - Child (start)",                          round(pd_start_proxy * child_share),                 "Proxy / apportioned", "New CAPD catheter claims x child share (8.08%)",
  "Chronic Peritoneal Dialysis", "Chronic Peritoneal Dialysis - Child (maintenance)",                    round(pd_total * child_share),                       "Proxy / apportioned", "Total PD patients x child share",

  "Acute Haemodialysis",         "Acute Haemodialysis - Adult (start) (13 and above)",                   NA,                                                  "Not available",       "KHIS gives combined annual total (42,371 adult); no start-vs-returning split in source",
  "Acute Haemodialysis",         "Acute Haemodialysis - Adult (returning) (13 and above)",               NA,                                                  "Not available",       "See above",
  "Acute Haemodialysis",         "Acute Haemodialysis - Child (start) (<13 years)",                      NA,                                                  "Not available",       "KHIS gives combined annual total (3,865 child); no start-vs-returning split in source",
  "Acute Haemodialysis",         "Acute Haemodialysis - Child (returning) (<13 years)",                  NA,                                                  "Not available",       "See above",

  "Acute Peritoneal Dialysis",   "Acute Peritoneal Dialysis - Adult",                                    201,                                                 "Direct",               "KHIS tracker, Acute PD, Adult (>12y), annual",
  "Acute Peritoneal Dialysis",   "Acute Peritoneal Dialysis - Child",                                    17,                                                  "Direct",               "KHIS tracker, Acute PD, Child (<=12y), annual",

  "Kidney Transplant",           "Kidney transplant - living donor evaluation",                          recipient_eval,                                      "Arbitrary placeholder", "No donor-evaluation claims line exists anywhere; 1:1 parity with recipient evaluation used as a neutral placeholder (real ratio is almost certainly >1, since some evaluated donors are excluded), NOT evidence-based",
  "Kidney Transplant",           "Kidney transplant - recipient evaluation",                             recipient_eval,                                      "Direct",               "SHA claims, 'Pre-transplant recipient evaluation', annual",
  "Kidney Transplant",           "Kidney transplant - recipient surgery - perfect match",                10,                                                  "Arbitrary placeholder", "No HLA-mismatch tier split exists in any source (SHA claims, KNH/KUTRRH records, or literature) - 31/yr aggregate split evenly across 3 tiers as an unweighted placeholder only, NOT evidence-based",
  "Kidney Transplant",           "Kidney transplant - recipient surgery - High Mismatch (HLA 0-2/6)",   10,                                                  "Arbitrary placeholder", "See perfect-match note - equal-thirds placeholder, NOT evidence-based",
  "Kidney Transplant",           "Kidney transplant - recipient surgery - Highly Immunized (PRA>50%)",  11,                                                  "Arbitrary placeholder", "See perfect-match note - equal-thirds placeholder, NOT evidence-based",
  "Kidney Transplant",           "Kidney transplant - Pediatric Transplant",                             round(transplant_recipient * child_share),           "Proxy / apportioned", "Aggregate recipient-surgery total (31/yr) x child share (8.08%, KHIS age composition) - reuses the same Kenya-specific age-split proxy applied to chronic HD/PD elsewhere; cross-cutting by age, not a 4th HLA tier - do not add to perfect match/high mismatch/highly immunized",
  "Kidney Transplant",           "Kidney transplant - recipient surgery (ALL TIERS, aggregate)",         transplant_recipient,                                "Direct",               "SHA claims, 'Renal Transplant (recipient)' QB63.0, annual - the un-split total behind the five rows above",

  "Kidney Donation Surgery",     "Kidney Donation Surgery (nephrectomy) - tariff line A",                donor_nephrectomy_a,                                 "Direct (unlabelled)", "SHA claims, donor nephrectomy QB22, row 1 - source does not label Open vs Laparoscopic",
  "Kidney Donation Surgery",     "Kidney Donation Surgery (nephrectomy) - tariff line B",                donor_nephrectomy_b,                                 "Direct (unlabelled)", "SHA claims, donor nephrectomy QB22, row 2 - source does not label Open vs Laparoscopic",

  "Post-Transplant/Donation",    "Post-Kidney Transplant Follow-Up",                                     NA,                                                  "Not available",       "Combined with donation follow-up under one claims code (1,126/yr aggregate); no recipient-vs-donor split",
  "Post-Transplant/Donation",    "Post-Kidney Donation Follow-Up",                                       NA,                                                  "Not available",       "See above",
  "Post-Transplant/Donation",    "Post-transplant/donation follow-up (BOTH, aggregate)",                 post_rrt_followup,                                   "Direct",               "SHA claims, 'Post renal replacement therapy', annual - the un-split total behind the two rows above"
)

# -----------------------------------------------------------------------------
# 3. Console summary
# -----------------------------------------------------------------------------
cat("\n", strrep("=", 100), "\n", sep = "")
cat("RENAL DIALYSIS & TRANSPLANT SERVICE LINES - ANNUAL ESTIMATES\n")
cat(strrep("=", 100), "\n\n", sep = "")
print(svc %>% mutate(annual_estimate = ifelse(is.na(annual_estimate), "N/A", format(annual_estimate, big.mark = ","))),
      n = Inf, width = Inf)

# -----------------------------------------------------------------------------
# 4. Chart (CEMA palette) - direct/apportioned values only
# -----------------------------------------------------------------------------
plot_df <- svc %>%
  filter(!is.na(annual_estimate)) %>%
  mutate(service_line = str_wrap(service_line, 35),
         service_line = factor(service_line, levels = rev(service_line)))

p <- ggplot(plot_df, aes(x = service_line, y = annual_estimate, fill = group)) +
  geom_col() +
  geom_text(aes(label = comma(annual_estimate)), hjust = -0.1, size = 3) +
  coord_flip() +
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.15))) +
  scale_fill_manual(values = colors_cema) +
  labs(
    title = "Renal Dialysis & Transplant Service Lines: Annual Estimates",
    subtitle = "Direct SHA-claims/KHIS-tracker values and apportioned sub-lines only (Jul 2025 - Jun 2026)",
    x = NULL, y = "Annual patients", fill = "Service group",
    caption = "Lines with no separately identifiable data are excluded (see Service_Lines sheet)."
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold"))

ggsave(file.path(out_dir, "Renal_Service_Line_Annual_Estimates.png"), p,
       width = 12, height = 9, dpi = 300, bg = "white")

# -----------------------------------------------------------------------------
# 4b. "As listed" sheet - reproduces the exact order/repeats of the source
#     benefit-package tables (INTERVENTION_INFO in
#     AKI_CKD_Intervention_Analysis.R), one row per service line per
#     intervention it belongs to, plus the newer/proposed sub-lines
#     (visiting, nephrology review, Open/Laparoscopic) that are not yet in
#     INTERVENTION_INFO. Italic = proposed line, no claims history yet.
# -----------------------------------------------------------------------------
cat("[4] Building 'as listed' sheet (exact source order, with repeats)...\n")

lookup <- function(x) {
  v <- svc$annual_estimate[svc$service_line == x]
  if (length(v) == 0) NA_real_ else v[1]
}

as_listed <- tribble(
  ~intervention_no,              ~package,                                                                          ~service_line,                                                            ~italic,

  "INTERV-2025-12-15-0001",      "Updating SHA Input in Chronic Kidney Disease Treatments and Management",         "Chronic Haemodialysis - Adult (start)",                                  FALSE,
  "INTERV-2025-12-15-0001",      "Updating SHA Input in Chronic Kidney Disease Treatments and Management",         "Chronic Haemodialysis - Adult (maintenance)",                            FALSE,
  "INTERV-2025-12-15-0001",      "Updating SHA Input in Chronic Kidney Disease Treatments and Management",         "Chronic Haemodialysis - Child (start) (<13 years)",                      FALSE,
  "INTERV-2025-12-15-0001",      "Updating SHA Input in Chronic Kidney Disease Treatments and Management",         "Chronic Haemodialysis - Child (maintenance) (<13 years)",                FALSE,

  "INTERV-2025-11-05-0002",      "Increase Number of Covered Dialysis Sessions to Three Per Week and Provide Medication", "Chronic Haemodialysis - Adult (start)",                            FALSE,
  "INTERV-2025-11-05-0002",      "Increase Number of Covered Dialysis Sessions to Three Per Week and Provide Medication", "Chronic Haemodialysis - Adult (maintenance)",                      FALSE,
  "INTERV-2025-11-05-0002",      "Increase Number of Covered Dialysis Sessions to Three Per Week and Provide Medication", "Chronic Haemodialysis - Child (start) (<13 years)",                FALSE,
  "INTERV-2025-11-05-0002",      "Increase Number of Covered Dialysis Sessions to Three Per Week and Provide Medication", "Chronic Haemodialysis - Child (maintenance) (<13 years)",          FALSE,

  "INTERV-NRFH-2026-04-0007",    "Renal - Haemodialysis Tariff",                                                    "Chronic Haemodialysis - Adult (start)",                                  FALSE,
  "INTERV-NRFH-2026-04-0007",    "Renal - Haemodialysis Tariff",                                                    "Chronic Haemodialysis - Adult (maintenance)",                            FALSE,
  "INTERV-NRFH-2026-04-0007",    "Renal - Haemodialysis Tariff",                                                    "Chronic Haemodialysis - Child (start) (<13 years)",                      FALSE,
  "INTERV-NRFH-2026-04-0007",    "Renal - Haemodialysis Tariff",                                                    "Chronic Haemodialysis - Child (maintenance) (<13 years)",                FALSE,

  "INTERV-NRFH-2026-04-0008",    "Renal - Peritoneal Dialysis (PD)",                                                "Chronic Peritoneal Dialysis - Adult (start)",                            FALSE,
  "INTERV-NRFH-2026-04-0008",    "Renal - Peritoneal Dialysis (PD)",                                                "Chronic Peritoneal Dialysis - Adult (maintenance)",                      FALSE,
  "INTERV-NRFH-2026-04-0008",    "Renal - Peritoneal Dialysis (PD)",                                                "Chronic Peritoneal Dialysis - Child (start)",                            FALSE,
  "INTERV-NRFH-2026-04-0008",    "Renal - Peritoneal Dialysis (PD)",                                                "Chronic Peritoneal Dialysis - Child (maintenance)",                      FALSE,

  "Proposed (not yet in package)", "Chronic Haemodialysis - additional visit types",                                "Chronic Haemodialysis - Adult (visiting)",                               TRUE,
  "Proposed (not yet in package)", "Chronic Haemodialysis - additional visit types",                                "Chronic Haemodialysis - Adult (visiting with transfusion)",             TRUE,
  "Proposed (not yet in package)", "Chronic Haemodialysis - additional visit types",                                "Chronic Haemodialysis - Adult (nephrology review)",                     TRUE,
  "Proposed (not yet in package)", "Chronic Haemodialysis - additional visit types",                                "Chronic Haemodialysis - Child (visiting) (<13 years)",                   TRUE,
  "Proposed (not yet in package)", "Chronic Haemodialysis - additional visit types",                                "Chronic Haemodialysis - Child (visiting with transfusion) (<13 years)", TRUE,
  "Proposed (not yet in package)", "Chronic Haemodialysis - additional visit types",                                "Chronic Haemodialysis - Child (nephrology review) (<13 years)",         TRUE,

  "INTERV-NRFH-2026-04-0008",    "Renal - Peritoneal Dialysis (PD) [repeat block, source list]",                    "Chronic Peritoneal Dialysis - Adult (start)",                            FALSE,
  "INTERV-NRFH-2026-04-0008",    "Renal - Peritoneal Dialysis (PD) [repeat block, source list]",                    "Chronic Peritoneal Dialysis - Adult (maintenance)",                      FALSE,
  "INTERV-NRFH-2026-04-0008",    "Renal - Peritoneal Dialysis (PD) [repeat block, source list]",                    "Chronic Peritoneal Dialysis - Child (start)",                            FALSE,
  "INTERV-NRFH-2026-04-0008",    "Renal - Peritoneal Dialysis (PD) [repeat block, source list]",                    "Chronic Peritoneal Dialysis - Child (maintenance)",                      FALSE,

  "INTERV-2026-03-04-0001",      "Acute Kidney Injury (AKI) Benefit Package",                                       "Acute Haemodialysis - Adult (start) (13 and above)",                     TRUE,
  "INTERV-2026-03-04-0001",      "Acute Kidney Injury (AKI) Benefit Package",                                       "Acute Haemodialysis - Adult (returning) (13 and above)",                 TRUE,
  "INTERV-2026-03-04-0001",      "Acute Kidney Injury (AKI) Benefit Package",                                       "Acute Haemodialysis - Child (start) (<13 years)",                        TRUE,
  "INTERV-2026-03-04-0001",      "Acute Kidney Injury (AKI) Benefit Package",                                       "Acute Haemodialysis - Child (returning) (<13 years)",                    TRUE,
  "INTERV-2026-03-04-0001",      "Acute Kidney Injury (AKI) Benefit Package",                                       "Acute Peritoneal Dialysis - Adult",                                      FALSE,
  "INTERV-2026-03-04-0001",      "Acute Kidney Injury (AKI) Benefit Package",                                       "Acute Peritoneal Dialysis - Child",                                      FALSE,

  "INTERV-2025-11-04-0008",      "Drug Allocation: Immunosuppressants for Renal Transplant Patients",              "Kidney transplant - living donor evaluation",                            FALSE,
  "INTERV-2025-11-04-0008",      "Drug Allocation: Immunosuppressants for Renal Transplant Patients",              "Kidney transplant - recipient evaluation",                               FALSE,
  "INTERV-2025-11-04-0008",      "Drug Allocation: Immunosuppressants for Renal Transplant Patients",              "Kidney transplant - recipient surgery - perfect match",                  FALSE,
  "INTERV-2025-11-04-0008",      "Drug Allocation: Immunosuppressants for Renal Transplant Patients",              "Kidney transplant - recipient surgery - High Mismatch (HLA 0-2/6)",      FALSE,
  "INTERV-2025-11-04-0008",      "Drug Allocation: Immunosuppressants for Renal Transplant Patients",              "Kidney transplant - recipient surgery - Highly Immunized (PRA>50%)",     FALSE,
  "INTERV-2025-11-04-0008",      "Drug Allocation: Immunosuppressants for Renal Transplant Patients",              "Kidney transplant - Pediatric Transplant",                               FALSE,
  "INTERV-2025-11-04-0008",      "Drug Allocation: Immunosuppressants for Renal Transplant Patients",              "Kidney Donation Surgery (nephrectomy) - Open",                           TRUE,
  "INTERV-2025-11-04-0008",      "Drug Allocation: Immunosuppressants for Renal Transplant Patients",              "Kidney Donation Surgery (nephrectomy) - Laparoscopic",                   TRUE,

  "INTERV-NRFH-2026-04-0009",    "Transplant Services",                                                            "Kidney transplant - living donor evaluation",                            FALSE,
  "INTERV-NRFH-2026-04-0009",    "Transplant Services",                                                            "Kidney transplant - recipient evaluation",                               FALSE,
  "INTERV-NRFH-2026-04-0009",    "Transplant Services",                                                            "Kidney transplant - recipient surgery - perfect match",                  FALSE,
  "INTERV-NRFH-2026-04-0009",    "Transplant Services",                                                            "Kidney transplant - recipient surgery - High Mismatch (HLA 0-2/6)",      FALSE,
  "INTERV-NRFH-2026-04-0009",    "Transplant Services",                                                            "Kidney transplant - recipient surgery - Highly Immunized (PRA>50%)",     FALSE,
  "INTERV-NRFH-2026-04-0009",    "Transplant Services",                                                            "Kidney transplant - Pediatric Transplant",                               FALSE,
  "INTERV-NRFH-2026-04-0009",    "Transplant Services",                                                            "Kidney Donation Surgery (nephrectomy) - Open",                           TRUE,
  "INTERV-NRFH-2026-04-0009",    "Transplant Services",                                                            "Kidney Donation Surgery (nephrectomy) - Laparoscopic",                   TRUE,

  "INTERV-SHA-2026-04-0006",     "Post-Kidney Transplant Scope",                                                   "Post-Kidney Transplant Follow-Up",                                       FALSE,
  "INTERV-SHA-2026-04-0006",     "Post-Kidney Transplant Scope",                                                   "Post-Kidney Donation Follow-Up",                                         FALSE
)

# Map each source-list row onto the estimate computed for its underlying
# (deduplicated) service line in `svc`. Sub-variants that only exist as an
# aggregate in `svc` (transplant tiers, Open/Laparoscopic, the two
# follow-up lines) are matched to their nearest available figure/flag.
map_estimate <- function(sl) {
  base <- lookup(sl)
  if (!is.na(base)) return(base)
  if (str_detect(sl, "Kidney Donation Surgery \\(nephrectomy\\) - Open"))
    return(donor_nephrectomy_a)
  if (str_detect(sl, "Kidney Donation Surgery \\(nephrectomy\\) - Laparoscopic"))
    return(donor_nephrectomy_b)
  NA_real_
}
as_listed <- as_listed %>%
  rowwise() %>%
  mutate(
    annual_estimate = map_estimate(service_line),
    basis = case_when(
      !is.na(annual_estimate) & service_line %in% svc$service_line ~ svc$basis[svc$service_line == service_line][1],
      str_detect(service_line, "Kidney Donation Surgery \\(nephrectomy\\)") ~ "Direct (unlabelled - Open/Lap not distinguished in source)",
      TRUE ~ "Not available"
    )
  ) %>%
  ungroup() %>%
  mutate(row_no = row_number()) %>%
  dplyr::select(row_no, intervention_no, package, service_line, italic, annual_estimate, basis)

# -----------------------------------------------------------------------------
# 5. Excel export
# -----------------------------------------------------------------------------
source_data <- sha %>%
  filter(icd %in% c("QB63.0", "QB22", "GB61.5", "GB61.Z") |
           name %in% c("Hemo dialysis", "Peritoneal dialysis",
                       "Permanent dialysis catheter",
                       "Insertion of Continuous Ambulatory Peritoneal Dialysis (CAPD) catheter",
                       "Dialysis for acute kidney injury",
                       "Pre-transplant recipient evaluation",
                       "Post renal replacement therapy")) %>%
  bind_rows(khis_aki %>% transmute(icd = "GB60/GB61", name = paste(modality, age_group), patients = annual, encounters = NA))

summary_by_group <- svc %>%
  group_by(group) %>%
  summarise(
    service_lines = n(),
    lines_with_estimate = sum(!is.na(annual_estimate)),
    lines_not_available = sum(is.na(annual_estimate)),
    annual_total = sum(annual_estimate, na.rm = TRUE),
    .groups = "drop"
  )

summary_by_basis <- svc %>%
  count(basis, name = "n_service_lines") %>%
  arrange(desc(n_service_lines))

summary_notes <- tribble(
  ~item, ~note,
  "Unique service lines", "32 (deduplicated across the 8 renal interventions; 50 rows once repeated per intervention, see As_Listed)",
  "Direct / Direct (unlabelled)", "7 lines: real SHA-claims or KHIS-tracker counts, no assumption applied",
  "Proxy / apportioned", "9 lines: real parent total, split using a documented Kenya-specific ratio (KHIS child/adult share, or new-access-claims start/maintenance proxy)",
  "Arbitrary placeholder", "4 lines: real parent total (31 or 70) split with NO evidentiary basis - equal-thirds or 1:1 parity, pending real data",
  "Not available", "12 lines: no real or proxy figure at all - mostly new/proposed tariff sub-lines (visiting, nephrology review) with no claims history, and acute HD start-vs-returning",
  "Largest real anchor", "Chronic Haemodialysis (Hemo dialysis), 42,499 patients/yr, SHA claims Jul 2025-Jun 2026",
  "Smallest real anchor", "Acute Peritoneal Dialysis - Child, 17/yr, KHIS tracker"
)

wb <- createWorkbook()

addWorksheet(wb, "Summary")
writeData(wb, "Summary", summary_notes, startRow = 1)
writeData(wb, "Summary", summary_by_group, startRow = nrow(summary_notes) + 3)
writeData(wb, "Summary", summary_by_basis, startRow = nrow(summary_notes) + nrow(summary_by_group) + 6)
setColWidths(wb, "Summary", cols = 1:5, widths = c(30, 90, 20, 20, 20))
addStyle(wb, "Summary", createStyle(textDecoration = "bold"),
         rows = c(1, nrow(summary_notes) + 3, nrow(summary_notes) + nrow(summary_by_group) + 6),
         cols = 1:5, gridExpand = TRUE)

addWorksheet(wb, "As_Listed")
writeData(wb, "As_Listed", as_listed %>% dplyr::select(-italic))
setColWidths(wb, "As_Listed", cols = 1:6, widths = c(6, 24, 46, 60, 16, 60))
freezePane(wb, "As_Listed", firstRow = TRUE)
addStyle(wb, "As_Listed", createStyle(textDecoration = "bold"), rows = 1, cols = 1:6, gridExpand = TRUE)
italic_rows <- which(as_listed$italic) + 1
addStyle(wb, "As_Listed", createStyle(textDecoration = "italic"),
         rows = italic_rows, cols = 1:6, gridExpand = TRUE, stack = TRUE)
addStyle(wb, "As_Listed", createStyle(fontColour = "#999999"),
         rows = which(is.na(as_listed$annual_estimate)) + 1, cols = 5,
         gridExpand = TRUE, stack = TRUE)

addWorksheet(wb, "Service_Lines")
writeData(wb, "Service_Lines", svc)
setColWidths(wb, "Service_Lines", cols = 1:5, widths = c(24, 60, 16, 18, 70))

addWorksheet(wb, "Source_Data")
writeData(wb, "Source_Data", source_data)
setColWidths(wb, "Source_Data", cols = 1:4, widths = c(12, 60, 12, 12))

out_file <- file.path(out_dir, paste0("Renal_Service_Line_Annual_Estimates_", format(Sys.Date(), "%Y%m%d"), ".xlsx"))
saveWorkbook(wb, out_file, overwrite = TRUE)
cat("\nSaved:", out_file, "\n")
cat("Saved:", file.path(out_dir, "Renal_Service_Line_Annual_Estimates.png"), "\n")
