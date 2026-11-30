## Per-package intervention classification -- combined / separate / removed.
## This is the ONLY place a package's references get classified. Every
## package-specific report (renal_ranking.R, hematology_ranking.R, ...)
## looks up its own entry here, and final_ranking.R loops over every entry
## to build the cross-package ranking -- so adding a new package (maternal,
## etc.) means adding one list entry below, nothing else.
##
##   package_name -- must match the `package` column in the cleaned scores
##                   file exactly
##   combined      -- references averaged into one intervention-level row,
##                    labelled by the intervention name
##   separate      -- references left as individual service rows, no
##                    averaging across services
##   partial       -- OPTIONAL. A named list, reference -> either:
##                     (a) a vector of service names: just those services
##                         are averaged into one row (named by the
##                         intervention, like `combined`), while every
##                         other service under that same reference stays
##                         individual (like `separate`) -- see maternal
##                         below, or
##                     (b) a named list of such vectors, for SEVERAL
##                         combined subgroups from the same reference, each
##                         labelled by its own name instead of the
##                         intervention name (e.g. list("Insert catheter" =
##                         c(...), "Removal" = c(...))) -- see renal below.
##                     Either way, every service not named under that
##                     reference stays individual (like `separate`).
##   removed       -- references excluded from the ranking entirely
##                    (duplicate data entry, or superseded by another
##                    intervention) -- a `reference` / `reason` tibble, or
##                    an empty one (see hematology below) if nothing in
##                    this package has been flagged that way
##
## A package's reference showing up in the data that isn't in `combined`,
## `separate`, `partial`'s names, or `removed` stops the relevant script
## rather than silently guessing -- see check_classification() in
## ranking_functions.R. A service name inside `partial` that doesn't match
## the data (wrong case, extra space, ...) stops it too -- see
## check_partial_services().

PACKAGE_DEFINITIONS <- list(
  renal = list(
    package_name = "Renal Care Services Package",

    ## - 2 dialysis-coverage services
    ## - the 6-service Acute Kidney Injury benefit package
    ## - the 2 tariff-increase interventions (haemodialysis, PD), each
    ##   already a single "service name" worth of consumables/overhead
    ##   services
    combined = c(
      "INTERV-2026-03-04-0001"
    ),

    ## - post-transplant/donation follow-up scope
    ## - the transplant tariff increase (8 services)
    separate = c(
      "INTERV-SHA-2026-08-0006",
      "INTERV-NRFH-2026-08-0009"
    ),

    removed = tibble::tribble(
      ~reference,                ~reason,
      "INTERV-2025-11-04-0008",  "Drug allocation -- addressed under INTERV-SHA-2026-08-0006",
      "INTERV-2025-12-15-0001",  "Duplicate intervention"
    ),

    ## The haemodialysis and PD tariff-increase references, plus the
    ## haemodialysis dialysis-coverage reference, all split the same way:
    ## the "start" service(s) combined into one row renamed "Insertion of
    ## catheter", the "maintenance" service(s) combined into one row
    ## renamed "Dialysis". INTERV-2025-11-05-0002 only carries maintenance
    ## services in the data (no start pair for that reference), so it gets
    ## a "Dialysis" group only.
    partial = list(
      "INTERV-NRFH-2026-08-0007" = list(
        "Insertion of catheter" = c(
          "Chronic Haemodialysis - Adult (start)",
          "Chronic Haemodialysis - Child (start) (<13 years)"
        ),
        "Dialysis" = c(
          "Chronic Haemodialysis - Adult (maintenance)",
          "Chronic Haemodialysis - Child (maintenance) (<13 years)"
        )
      ),
      "INTERV-2025-11-05-0002" = list(
        "Dialysis" = c(
          "Chronic Haemodialysis - Adult (maintenance)",
          "Chronic Haemodialysis - Child (maintenance) (<13 years)"
        )
      ),
      "INTERV-NRFH-2026-08-0008" = list(
        "Insertion of catheter" = c(
          "Chronic Peritoneal Dialysis - Adult (start)",
          "Chronic Peritoneal Dialysis - Child (start)"
        ),
        "Dialysis" = c(
          "Chronic Peritoneal Dialysis - Adult (maintenance)",
          "Chronic Peritoneal Dialysis - Child (maintenance)"
        )
      )
    )
  ),

  hematology = list(
    package_name = "Hematology and Oncology services",

    # combined = c(
    #   "INTERV-NCD-PRG-2026-08-0016"

    # ),
    combined = c(),

    separate = c(
      "INTERV-NRFH-2026-08-0015",
      "INTERV-NRFH-2026-08-0016",
      "INTERV-NCD-PRG-2026-08-0027",
      "INTERV-NCD-PRG-2026-08-0018",
      "INTERV-NCD-PRG-2026-08-0014",
      "INTERV-NCD-PRG-2026-08-0015",
      "INTERV-NCD-PRG-2026-08-0013",
      "INTERV-NRFH-2026-08-0019",
      "INTERV-NCD-PRG-2026-08-0016"
    ),

    ## Empty for this package: nothing classified as duplicate/superseded.
    removed = tibble::tibble(reference = character(0), reason = character(0))
  ),

  screening = list(
    package_name = "Screening & Management of Pre-Cancerous Lesions",

    ## Nothing combined for this package -- every reference is its own
    ## individual service row(s), no averaging across services.
    combined = c(),

    separate = c(
      "INTERV-NCD-PRG-2026-08-0007",
      "INTERV-NCD-PRG-2026-08-0008",
      "INTERV-NCD-PRG-2026-08-0009",
      "INTERV-NCD-PRG-2026-08-0010",
      "INTERV-NCD-PRG-2026-08-0011",
      "INTERV-NCD-PRG-2026-08-0012"
    ),

    ## Empty for this package: nothing classified as duplicate/superseded.
    removed = tibble::tibble(reference = character(0), reason = character(0))
  ),
  mental = list(
    package_name = "Mental Health & Wellness Package",

    ## - neurodevelopmental disorders training (4 services)
    ## - 1st- and 2nd-generation long-acting injectable antipsychotic rebates
    ## - the alternative high-cost interventions bundle (LAI + outpatient MH)
    ## - the outpatient mental health benefit (counselling, psychotherapy, ...)
    combined = c(
      "INTERV-2025-12-11-0015",
      "INTERV-2026-03-25-0012",
      "INTERV-2026-03-25-0013",
      "INTERV-SHA-2026-08-0010",
      "INTERV-SHA-2026-08-0011"
    ),

    separate = c(
      "INTERV-2026-03-25-0005",
      "INTERV-2026-03-25-0014",
      "INTERV-2026-03-25-0015"

    ),

    ## Empty for this package: nothing classified as duplicate/superseded.
    removed = tibble::tibble(reference = character(0), reason = character(0))
  ),

  maternal = list(
    package_name = "Maternity, Neonatal and Child Health Services",

    ## - 24-condition High-Risk Antenatal Mothers (Level 6) package
    ## - Maternal Complication Management (5 conditions: Eclampsia, PPH, ...)
    ## - Post-Abortion Care, medical and surgical (13 variants)
    combined = c(
      "INTERV-2026-03-23-0005",
      "INTERV-RMNCAH-2026-08-0006",
      "INTERV-RMNCAH-2026-08-0011"
    ),

    ## Only SOME of this reference's services are averaged together (named
    ## by the intervention); the rest stay individual, separate rows --
    ## whatever's left over after the named services is worked out from the
    ## data itself (see check_partial_services()/build_package_scores() in
    ## ranking_functions.R), not listed a second time here.
    partial = list(
      ## Delivery Tariff Revision + Unbundling of Labour Monitoring (7
      ## services total): the 5 uncomplicated-SVD delivery modes averaged
      ## into one row; "Monitoring in labour" and "Delivery via Caesarean
      ## section" stay separate -- 5 combined + 2 separate
      "INTERV-RMNCAH-2026-08-0005" = c(
        "Uncomplicated SVD Singleton",
        "Uncomplicated SVD Induction of Labour",
        "Uncomplicated SVD Vaccum delivery-reusable vacuum KIWI cup",
        "Uncomplicated SVD Twins",
        "Uncomplicated SVD Vaccum delivery-Disposable vacuum cup"
      ),

      ## Anti-D Serum and Blood Thinner for Expectant women (5 services
      ## total): the 3 Anti-D services averaged into one row; the 2 blood
      ## thinner services (oral + injectable) stay separate -- 3 combined +
      ## 2 separate
      "INTERV-2026-03-30-0005" = c(
        "Anti-D antenatal",
        "Anti-D Serum for Rhesus negative Women",
        "Anti-D post-delivery"
      )
    ),

    ## - preterm/NICU billing: Caffeine citrate (daily) + Surfactant therapy
    ##   (one-off) -- both cover "Unstable Preterm at NICU"/"...in NBU"
    ## - Preconception Care Package
    ## - GBV First-Line Clinical and Psychosocial Services
    separate = c(
      "INTERV-2026-03-23-0003",
      "INTERV-2026-03-23-0004",
      "INTERV-RMNCAH-2026-08-0001",
      "INTERV-RMNCAH-2026-08-0012"
    ),

    ## Empty for this package: nothing classified as duplicate/superseded.
    removed = tibble::tibble(reference = character(0), reason = character(0))
  )

  ## next_package = list(
  ##   package_name = "...",
  ##   combined = c(...),
  ##   separate = c(...),
  ##   partial  = list("INTERV-..." = c("service name", ...)),  # optional
  ##   removed  = tibble::tribble(~reference, ~reason, ...)
  ## ),
)
