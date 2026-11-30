# =============================================================================
# Slide_BoD_Estimation_Process.R
# One-slide process map: how burden-of-disease case/DALY estimates were built
# for the Renal, Maternal & Child Health, Mental Health, and Optical Care
# packages. Draws the 5-stage pipeline (data -> clean -> multi-method
# triangulation -> DALY -> package/service allocation) shared across all four
# packages, plus each package's ICD-11 scope, GBD disability weight, and
# primary KHIS/DHIS2 data source.
#
# Mirrors the shared pipeline in R/03_clean_data.R, R/04_load_reference.R,
# R/05_bod_methods.R, R/06_service_classification.R and the six-method
# triangulation pattern used in master_aki_ckd.R / ommaya.R /
# "INTERV-NRFH-2026-04-0001 Optical Care.R".
#
# Output: Outputs/Slide_BoD_Estimation_Process.png (13.333 x 7.5 in, 300 dpi)
# =============================================================================

library(ggplot2)
library(grid)

# --- CEMA brand palette -- use for all plots in this project -----------------
colors_cema <- c(
  "#27aae1",  # bright blue  - pipeline stage accent
  "#fe7501",  # orange       - Maternal & Child Health package
  "#084887",  # dark blue    - Renal package
  "#efca08",  # yellow       - formula / highlight accent
  "#497048",  # green        - Mental Health package
  "#006d77"   # teal         - Optical Care package
)

STAGE_COL   <- colors_cema[1]
INK         <- "#1c2733"
PANEL_BG    <- "#f4f7f9"
CARD_BG     <- "#ffffff"
BORDER      <- "#c7d2da"

pkg_colors <- c(
  "Renal"                    = colors_cema[3],
  "Maternal & Child Health"  = colors_cema[2],
  "Mental Health"            = colors_cema[5],
  "Optical Care"             = colors_cema[6],
  "Surgical"                 = colors_cema[1]
)

if (!dir.exists("Outputs")) dir.create("Outputs")

# -----------------------------------------------------------------------------
# 1. Canvas (16:9 slide, coordinate space 0-100 x, 0-56.25 y)
# -----------------------------------------------------------------------------
W <- 100; H <- 56.25

p <- ggplot() +
  xlim(0, W) + ylim(0, H) +
  coord_equal(expand = FALSE, clip = "off") +
  theme_void() +
  theme(
    plot.background  = element_rect(fill = PANEL_BG, color = NA),
    panel.background = element_rect(fill = PANEL_BG, color = NA),
    plot.margin      = margin(6, 8, 6, 8)
  )

# -----------------------------------------------------------------------------
# 2. Header
# -----------------------------------------------------------------------------
p <- p +
  annotate("text", x = 2, y = H - 2.6,
           label = "How the burden-of-disease estimates were built",
           hjust = 0, vjust = 1, size = 8, fontface = "bold", color = "#fe7501") +
  annotate("text", x = 2, y = H - 5.6,
           label = "Shared 5-stage pipeline applied to the Renal, Maternal & Child Health, Mental Health, Optical Care, and Surgical packages   -   CEMA, Kenya MOH DHIS2/KHIS data, GBD 2019 disability weights",
           hjust = 0, vjust = 1, size = 3.6, color = "#5b6b78")

# -----------------------------------------------------------------------------
# 3. Five-stage pipeline (main process map)
# -----------------------------------------------------------------------------
stages <- data.frame(
  step  = 1:5,
  title = c("Data inputs", "Clean &\nstandardise", "Multi-method\ncase estimation",
            "Burden metrics", "Package &\nservice allocation"),
  body  = c(
    "DHIS2 M&M tracker | KHIS aggregate\n(MOH 735/717/750/711) | MOH 718\nreporting rate | facility registry &\nweights | population/life expectancy |\nICD-11 ref | GBD disability weights |\nutilization data",
    "Parse dates, age (22 bands), sex |\nresolve cause-of-death fallback chain |\nclean & join ICD-11 codes | aggregate to\ncounty x year x sex x age x KEPH level |\nfilter to package ICD-11 scope",
    "6 parallel estimates per stratum,\nadjusting raw cases for underreporting:\nUnadjusted | M1 Facility | M1b Level 4-6 |\nM2 Catchment pop | M3 Bed capacity |\nM5 MOH 718 (+ M0 KHIS triangulation) |\nBayesian method",
    "Right-anchored to full population grid:\nprevalence & mortality rate /100k |\nYLD = cases x disability weight |\nYLL = deaths x life expectancy |\nDALY = YLL + YLD, with 95% CI",
    "HTA service-classification workbook\napplies each package's registered %\nsplit to allocate total burden across\nspecific interventions/services, by\ncounty and year"
  ),
  stringsAsFactors = FALSE
)

n <- nrow(stages)
gap    <- 1.6
box_w  <- (W - 4 - gap * (n - 1)) / n
box_x0 <- 2 + (0:(n - 1)) * (box_w + gap)
box_y1 <- H - 8.6
box_y0 <- 23.5

for (i in seq_len(n)) {
  x0 <- box_x0[i]; x1 <- x0 + box_w
  # card
  p <- p + annotate("rect", xmin = x0, xmax = x1, ymin = box_y0, ymax = box_y1,
                     fill = CARD_BG, color = BORDER, linewidth = 0.4)
  # step number chip
  p <- p + annotate("rect", xmin = x0, xmax = x0 + 3.2, ymin = box_y1 - 3.2,
                     ymax = box_y1, fill = STAGE_COL, color = NA) +
    annotate("text", x = x0 + 1.6, y = box_y1 - 1.6, label = i,
             color = "white", fontface = "bold", size = 4.6)
  # title
  p <- p + annotate("text", x = x0 + box_w / 2, y = box_y1 - 4.6,
                     label = stages$title[i], color = INK, fontface = "bold",
                     size = 3.9, lineheight = 0.95)
  # body
  p <- p + annotate("text", x = x0 + 0.7, y = box_y1 - 8.1,
                     label = stages$body[i], hjust = 0, vjust = 1,
                     color = "#3b4a56", size = 2.55, lineheight = 1.12)
  # connecting arrow to next stage
  if (i < n) {
    p <- p + annotate("segment", x = x1, xend = x1 + gap,
                       y = (box_y0 + box_y1) / 2, yend = (box_y0 + box_y1) / 2,
                       color = STAGE_COL, linewidth = 0.9,
                       arrow = arrow(length = unit(2, "mm"), type = "closed"))
  }
}

# -----------------------------------------------------------------------------
# 4. DALY formula strip (feeds off stage 4)
# -----------------------------------------------------------------------------
p <- p + annotate("rect", xmin = 2, xmax = W - 2, ymin = 20.5, ymax = 22.6,
                   fill = "#fff7d9", color = colors_cema[4], linewidth = 0.4) +
  annotate("text", x = W / 2, y = 21.55,
           label = "DALY = YLL (deaths x remaining life expectancy) + YLD (adjusted cases x GBD 2019 disability weight)   -   compared across all 6 triangulation methods, per county x year x age x sex",
           size = 2.75, color = "#6b5300", fontface = "bold")

# -----------------------------------------------------------------------------
# 5. Package strip: ICD-11 scope, disability weight, primary source
# -----------------------------------------------------------------------------
pkg <- data.frame(
  name    = c("Renal", "Maternal & Child Health", "Mental Health", "Optical Care", "Surgical"),
  icd     = c("GB60-GB61 (AKI, CKD\nstages 1-5) + kidney\ntransplant & post-\ntransplant care",
              "JA00-JB2Z + newborn/\nRMNCAH block (preconception,\nANC, delivery,\ncomplications)",
              "6A00-6E8Z (mood,\npsychotic, substance-use\n& related disorders)",
              "9d00.0-9d00.z (myopia,\nhypermetropia, astigmatism,\npresbyopia & other\nrefraction)",
              NA_character_),
  source  = c("DHIS2 M&M tracker +\nMOH 718",
              "DHIS2 M&M tracker\n(RMNCAH tab)",
              "MOH 711/750 + DHIS2\nM&M tracker + utilization\ndata",
              "MOH 735/717 (KHIS) +\nDHIS2 M&M tracker",
              NA_character_),
  dw_note = c(NA_character_, NA_character_, NA_character_, NA_character_,
              "Procedure-specific GBD\n2019 weights only, e.g.\narthroplasty 0.165,\nlaparoscopic/endoscopy\n0.324"),
  stringsAsFactors = FALSE
)
pkg$color <- pkg_colors[pkg$name]

m <- nrow(pkg)
pgap   <- 1.6
pbox_w <- (W - 4 - pgap * (m - 1)) / m
pbox_x0 <- 2 + (0:(m - 1)) * (pbox_w + pgap)
pbox_y1 <- 19.2
pbox_y0 <- 2.2

p <- p + annotate("text", x = 2, y = pbox_y1 + 1.2,
                   label = "Applied per package  -  ICD-11 scope, disability weight source from GBD, and primary KHIS/DHIS2 + utilization data feed (Surgical: GBD disability weights only)",
                   hjust = 0, size = 2.9, fontface = "bold", color = INK)

for (i in seq_len(m)) {
  x0 <- pbox_x0[i]; x1 <- x0 + pbox_w
  p <- p + annotate("rect", xmin = x0, xmax = x1, ymin = pbox_y0, ymax = pbox_y1,
                     fill = CARD_BG, color = BORDER, linewidth = 0.4) +
    annotate("rect", xmin = x0, xmax = x1, ymin = pbox_y1 - 0.7, ymax = pbox_y1,
             fill = pkg$color[i], color = NA) +
    annotate("text", x = x0 + 0.6, y = pbox_y1 - 2.1, label = pkg$name[i],
             hjust = 0, vjust = 1, fontface = "bold", size = 3.1, color = pkg$color[i])

  if (!is.na(pkg$icd[i])) {
    p <- p + annotate("text", x = x0 + 0.6, y = pbox_y1 - 4.4,
                       label = paste0("ICD-11: ", pkg$icd[i]),
                       hjust = 0, vjust = 1, size = 2.25, color = "#3b4a56", lineheight = 1.08) +
      annotate("text", x = x0 + 0.6, y = pbox_y0 + 1.8,
               label = paste0("Source: ", pkg$source[i]),
               hjust = 0, vjust = 0, size = 2.15, color = "#5b6b78", lineheight = 1.08, fontface = "italic")
  } else {
    p <- p + annotate("text", x = x0 + 0.6, y = pbox_y1 - 4.4,
                       label = paste0("Disability weight: ", pkg$dw_note[i]),
                       hjust = 0, vjust = 1, size = 2.25, color = "#3b4a56", lineheight = 1.08) +
      annotate("text", x = x0 + 0.6, y = pbox_y0 + 1.8,
               label = "No single ICD-11 scope -\nprocedure-based interventions",
               hjust = 0, vjust = 0, size = 2.15, color = "#5b6b78", lineheight = 1.08, fontface = "italic")
  }
}

# -----------------------------------------------------------------------------
# 6. Save
# -----------------------------------------------------------------------------
ggsave("Outputs/Slide_BoD_Estimation_Process.png", p,
       width = 13.333, height = 7.5, dpi = 300, bg = PANEL_BG)
ggsave("Outputs/Slide_BoD_Estimation_Process.pdf", p,
       width = 13.333, height = 7.5, bg = PANEL_BG)

message("Saved: Outputs/Slide_BoD_Estimation_Process.png (and .pdf)")
