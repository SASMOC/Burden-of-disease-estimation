# Harvest the disability weights already used across the project's analysis scripts
# (str_detect(final_code, 'pattern') ~ <dw> inside case_when blocks) and merge them
# into config/disability_weights.csv at ICD-11 4-character condition level.
# Existing rows in the CSV always win. Where several scripts give different weights
# for the same 4-character code, the median is used and the spread is recorded.
# Run interactively: source("R/harvest_disability_weights.R")
suppressMessages({ library(stringr); library(dplyr); library(readr) })

files <- list.files(".", pattern = "\\.[Rr]$", recursive = TRUE, full.names = TRUE)
files <- files[!grepl("^\\./(R/harvest|BoD_integrated)", files)]
rx <- "str_detect\\(\\s*[A-Za-z_.$]*[Cc]ode[A-Za-z_.]*\\s*,\\s*(['\"])(.+?)\\1\\s*\\)\\s*~\\s*([0-9]*\\.?[0-9]+)"
hits <- lapply(files, function(f) {
  l <- tryCatch(readLines(f, warn = FALSE), error = function(e) character())
  m <- str_match_all(l, rx)
  m <- do.call(rbind, m[lengths(m) > 0])
  if (is.null(m) || !nrow(m)) return(NULL)
  tibble(file = basename(f), pattern = m[, 3], dw = as.numeric(m[, 4]))
}) |> bind_rows()

expanded <- hits |>
  mutate(alt = str_split(pattern, "\\|")) |> tidyr::unnest(alt) |>
  mutate(alt = str_to_lower(str_remove_all(alt, "\\\\|\\.|\\^|\\$|\\(|\\)")),
         prefix = substr(alt, 1, 4)) |>
  filter(str_detect(prefix, "^[0-9][a-z0-9]{1,3}$"), nchar(alt) >= 2, dw >= 0.001, dw < 1)

harv <- expanded |> group_by(code_prefix = prefix) |>
  summarise(n_scripts = n_distinct(file), dw_min = min(dw), dw_max = max(dw), dw = round(median(dw), 3),
            source = paste0("harvested from project scripts (", n_distinct(file), " script(s); range ",
                            min(dw), "-", max(dw), ")"), .groups = "drop")

cur <- read_csv("config/disability_weights.csv", show_col_types = FALSE) |> select(code_prefix, dw, source)
out <- bind_rows(cur, harv |> filter(!code_prefix %in% cur$code_prefix) |> select(code_prefix, dw, source)) |>
  arrange(code_prefix)
write_csv(out, "config/disability_weights.csv")
write_csv(harv, "Outputs/disability_weights_harvest_audit.csv")
cat(sprintf("Disability weights: %d existing + %d harvested = %d codes (conflicting scripts: %d)\n",
            nrow(cur), nrow(out) - nrow(cur), nrow(out), sum(harv$dw_max > harv$dw_min * 1.5 & harv$n_scripts > 1)))
