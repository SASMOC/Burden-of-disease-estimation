# Moves cached Bayesian fits whose national M7 estimate is implausible versus M1/M1b to cache/bayes_suspect/,
# so the next run refits them (with the retry + tighter guard). Matching is by the exact national median.
suppressMessages({library(arrow); library(dplyr); library(tidyr)})
ds <- open_dataset(list.files("Outputs/Surgical_BoD_20261014", "^Surgical_BoD_long_.*parquet$", full.names = TRUE)[1])
x <- ds |> filter(level == "national", measure %in% c("cases", "deaths"), source %in% c("Bayesian", "M1_Facility", "M1b_Level4_6")) |>
  select(gid, label, group_type, measure, source, value) |> collect()
w <- x |> pivot_wider(names_from = source, values_from = value) |>
  mutate(r1 = Bayesian / M1_Facility, r1b = Bayesian / M1b_Level4_6, diff = Bayesian - pmax(M1_Facility, M1b_Level4_6))
s <- w |> filter(r1 > 1.5, r1b > 1.3, diff >= 5)
cat("suspect (group, measure) pairs:", nrow(s), "| distinct groups:", n_distinct(s$gid), "\n")
dir.create("Surgical_BoD/cache/bayes_suspect", showWarnings = FALSE)
f <- list.files("Surgical_BoD/cache/bayes", "_v4.rds$", full.names = TRUE)
nat <- bind_rows(lapply(f, function(p) { o <- readRDS(p)$summ; o <- o[o$level == "national" & o$measure %in% c("cases", "deaths"), ]
  tibble(file = p, measure = o$measure, med = o$median) }))
hit <- inner_join(s |> select(gid, measure, M7 = Bayesian), nat, by = "measure", relationship = "many-to-many") |> filter(abs(med - M7) < 1e-6 * pmax(1, M7))
files <- unique(hit$file); cat("cache files to refit:", length(files), "\n")
for (p in files) file.rename(p, file.path("Surgical_BoD/cache/bayes_suspect", basename(p)))
saveRDS(s, "Surgical_BoD/cache/suspect_m7.rds")
print(s |> arrange(desc(r1)) |> transmute(gid, g = substr(label, 1, 36), measure, M1 = round(M1_Facility), M1b = round(M1b_Level4_6), M7 = round(Bayesian), r1 = round(r1, 1)) |> head(45) |> as.data.frame())
