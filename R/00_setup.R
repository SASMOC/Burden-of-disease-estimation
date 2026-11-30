# =============================================================================
# 00_setup.R — Global environment, memory, and library loading
# =============================================================================

Sys.setenv('R_MAX_VSIZE' = 16000000000)

# Conditionally check macOS memory
if (Sys.info()[["sysname"]] == "Darwin") {
  try(system("vm_stat", intern = TRUE), silent = TRUE)
}

if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")

library(pacman)
suppressMessages(suppressWarnings(
p_load(
  here, tidyr, readr, janitor, dplyr, fuzzyjoin, readxl, ggplot2, sf,
  data.table, reshape2, furrr, arsenal, summarytools, VIM, lubridate,
  stringr, forcats, treemapify, zip, arrow, purrr, utils,
  epitools, boot, vroom, hablar, fastDummies, DT, plotly, ggrepel,
  scales, lme4, lmerTest, mice, Amelia, MASS, mgcv, glmmTMB,
  broom.mixed, performance, openxlsx
)
))
# Global options
options(
  dplyr.summarise.inform = FALSE,
  scipen                 = 999,
  digits                 = 6
)

message("[00_setup.R] Environment ready.")
