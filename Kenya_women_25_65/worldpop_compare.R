# Compare KNBS projections of Kenyan women aged 25-65 with WorldPop, 2025 and 2027
# WorldPop: Global2 age/sex structures R2025A v1, constrained, 1km, UN-adjusted ("UA")
#   DOI 10.5258/SOTON/WP00842. Female rasters per 5-year group are summed to national totals.
# KNBS: kpp2019::pop1 (national "Kenya" row).
# Only the 13 female groups 15-19..75-79 are downloaded (what Sprague needs for ages 25-65);
# the WorldPop server is slow (~0.1 MB/s), so add years to `years` only if needed.
# Single ages for both sources use the same Sprague split as women_25_65.R, so differences
# come from the sources, not from the method.
for (p in c("kpp2019", "rKenyaCensus", "terra")) if (!requireNamespace(p, quietly = TRUE))
  install.packages(p, repos = "https://cloud.r-project.org")
suppressMessages({library(rKenyaCensus); library(kpp2019); library(terra); library(dplyr)
  library(tidyr); library(ggplot2); library(openxlsx2)})
out <- path.expand("Kenya_women_25_65")
cache <- tools::R_user_dir("worldpop_ken", "cache"); dir.create(cache, recursive = TRUE, showWarnings = FALSE)
years <- c(2025, 2027)
groups <- c("25-29","30-34","35-39","40-44","45-49","50-54","55-59","60-64")
all5 <- c("0-4","5-9","10-14","15-19","20-24", groups, "65-69","70-74","75-79")
broad <- function(a) as.character(cut(a, c(24, 34, 44, 54, 65), labels = c("25-34","35-44","45-54","55-65")))

sprague <- matrix(c(-.0128, .0848, .1504, -.0240,  .0016,
                    -.0016, .0144, .2224, -.0416,  .0064,
                     .0064,-.0336, .2544, -.0336,  .0064,
                     .0064,-.0416, .2224,  .0144, -.0016,
                     .0016,-.0240, .1504,  .0848, -.0128), 5, byrow = TRUE)
split_single <- function(v) {
  out <- unlist(lapply(c(groups, "65-69"), function(gname) {
    i <- match(gname, all5); as.vector(sprague %*% v[all5[(i - 2):(i + 2)]])
  }))
  data.frame(Age = 25:69, Women = out) %>% filter(Age <= 65)
}

# ---- WorldPop: download (cached) and sum female rasters ----
wp_codes <- sprintf("%02d", seq(15, 75, 5))
wp_url <- function(y, a) sprintf(paste0("https://data.worldpop.org/GIS/AgeSex_structures/Global_2015_2030/",
  "R2025A/%d/KEN/v1/1km_ua/constrained/ken_f_%s_%d_CN_1km_R2025A_UA_v1.tif"), y, a, y)
wp_sum <- function(y, a) {
  f <- file.path(cache, basename(wp_url(y, a)))
  if (!file.exists(f)) {
    tmp <- paste0(f, ".part")
    for (attempt in 1:5) {
      ok <- tryCatch(download.file(wp_url(y, a), tmp, mode = "wb", quiet = TRUE), error = function(e) 1)
      if (ok == 0) break
      Sys.sleep(3 * attempt)
    }
    if (ok != 0) { unlink(tmp); stop("Download failed after 5 attempts: ", wp_url(y, a)) }
    file.rename(tmp, f)  # only complete downloads enter the cache
  }
  global(rast(f), "sum", na.rm = TRUE)[1, 1]
}
wp_raw <- expand.grid(Year = years, code = wp_codes, stringsAsFactors = FALSE)
wp_raw$Women <- mapply(wp_sum, wp_raw$Year, wp_raw$code)
# WorldPop 0-1 and 1-4 combine into 0-4; other codes are 5-year groups starting at that age
wp5 <- wp_raw %>%
  mutate(AgeGroup = case_when(code %in% c("00","01") ~ "0-4", code == "90" ~ "90+",
                              TRUE ~ paste0(as.integer(code), "-", as.integer(code) + 4))) %>%
  group_by(Year, AgeGroup) %>% summarise(Women = sum(Women), .groups = "drop")
write.csv(wp5, file.path(out, "worldpop_kenya_female_5yr_2025_2027.csv"), row.names = FALSE)

# ---- KNBS ----
k <- pop1 %>% filter(county == "Kenya", gender == "Female", year %in% years) %>%
  transmute(Year = year, AgeGroup = as.character(age), Women = pop)
knbs_tot <- k %>% filter(AgeGroup == "All Ages") %>% select(Year, All_women = Women)

# ---- Single ages for both sources (same Sprague split) ----
single_for <- function(df5, y) { v <- df5 %>% filter(Year == y); split_single(setNames(v$Women, v$AgeGroup)) }
sa <- bind_rows(
  bind_rows(lapply(years, function(y) single_for(k, y) %>% mutate(Year = y))) %>%
    mutate(Source = "KNBS"),
  bind_rows(lapply(years, function(y) single_for(wp5, y) %>% mutate(Year = y))) %>%
    mutate(Source = "WorldPop")) %>%
  mutate(AgeGroup = ifelse(Age == 65, "65", paste0(5 * (Age %/% 5), "-", 5 * (Age %/% 5) + 4)),
         BroadGroup = broad(Age))
stopifnot(nrow(sa) == 2 * length(years) * 41, !anyNA(sa$Women), all(sa$Women > 0))

# ---- Comparison tables (every year present) ----
cmp_wide <- function(d) d %>% pivot_wider(names_from = Source, values_from = Women) %>%
  mutate(KNBS = round(KNBS), WorldPop = round(WorldPop), Difference = WorldPop - KNBS,
         `Pct difference` = WorldPop / KNBS - 1)
by_year <- sa %>% group_by(Year, Source) %>% summarise(Women = sum(Women), .groups = "drop") %>%
  cmp_wide() %>%
  left_join(knbs_tot %>% rename(`KNBS all women` = All_women), by = "Year") %>%
  mutate(`KNBS all women` = round(`KNBS all women`), `KNBS share 25-65` = KNBS / `KNBS all women`,
         `KNBS change 2025-27 %` = KNBS / lag(KNBS) - 1, `WorldPop change 2025-27 %` = WorldPop / lag(WorldPop) - 1)
# Standard 5-year groups taken directly from both sources (no splitting): 25-29 ... 65-69
g5 <- c(groups, "65-69")
direct5 <- bind_rows(k %>% filter(AgeGroup %in% g5) %>% mutate(Source = "KNBS"),
                     wp5 %>% filter(AgeGroup %in% g5) %>% mutate(Source = "WorldPop"))
by_group <- direct5 %>% cmp_wide() %>% mutate(AgeGroup = factor(AgeGroup, levels = g5)) %>%
  arrange(Year, AgeGroup)
# Totals from the same direct groups, with and without the full 65-69 group
by_group_tot <- bind_rows(
  direct5 %>% filter(AgeGroup %in% groups) %>% mutate(AgeGroup = "Total 25-64"),
  direct5 %>% mutate(AgeGroup = "Total 25-69")) %>%
  group_by(Year, AgeGroup, Source) %>% summarise(Women = sum(Women), .groups = "drop") %>% cmp_wide()
by_group_out <- bind_rows(by_group %>% mutate(AgeGroup = as.character(AgeGroup)), by_group_tot) %>%
  arrange(Year, factor(AgeGroup, levels = c(g5, "Total 25-64", "Total 25-69")))
print(as.data.frame(by_group_out), digits = 3)
by_age <- sa %>% select(Year, Age, AgeGroup, BroadGroup, Source, Women) %>% cmp_wide() %>% arrange(Year, Age)
ny <- length(years)
stopifnot(nrow(by_year) == ny, nrow(by_group) == 9 * ny, nrow(by_age) == 41 * ny, !anyNA(by_group))
pct_grid <- by_group %>% select(AgeGroup, Year, `Pct difference`) %>%
  pivot_wider(names_from = Year, values_from = `Pct difference`)
print(as.data.frame(by_year[, 1:5])); print(as.data.frame(pct_grid), digits = 2)

notes <- c(
  "WorldPop: Global2 age/sex structures R2025A v1, constrained 1km, UN-adjusted (totals match UN World Population Prospects). DOI 10.5258/SOTON/WP00842.",
  "WorldPop national totals = sum of all 1km female grid cells for each 5-year group and year.",
  "KNBS: official 2019-based projections (kpp2019::pop1, national row).",
  "Single ages for both sources: 5-year groups split with Sprague multipliers (same method); age 65 split from 65-69.",
  "Not compared: WorldPop 100m non-UN-adjusted version (hub id 81759); files are ~70 MB each and the server delivered ~0.1 MB/s.",
  "5-yr group sheet, heatmap and group chart use the published 5-year groups 25-29 ... 65-69 directly from both sources (no splitting).",
  "Pct difference = WorldPop / KNBS - 1. Positive = WorldPop higher.",
  "Rasters are cached outside iCloud in tools::R_user_dir('worldpop_ken','cache'); rerunning reuses them.")

# ---- Charts ----
theme_set(theme_minimal(base_size = 12))
cols <- c(KNBS = "#2a7ab0", WorldPop = "#e07b39")
ty <- by_year %>% select(Year, KNBS, WorldPop) %>% pivot_longer(-Year, names_to = "Source", values_to = "Women")
p1 <- ggplot(ty, aes(Year, Women / 1e6, colour = Source)) +
  geom_line(linewidth = 1) + geom_point(size = 2.6) +
  geom_text(aes(label = sprintf("%.2f", Women / 1e6), vjust = ifelse(Source == "KNBS", -1, 1.9)),
            size = 3.1, show.legend = FALSE) +
  scale_colour_manual(values = cols) + scale_x_continuous(breaks = years) +
  scale_y_continuous(expand = expansion(mult = .12)) +
  labs(title = "Kenyan women aged 25-65: KNBS vs WorldPop, 2025 and 2027",
       subtitle = "KNBS official projections vs WorldPop R2025A (UN-adjusted, summed 1km grids)",
       x = NULL, y = "Women (millions)", colour = NULL) + theme(legend.position = "top")
p2 <- ggplot(by_group, aes(factor(Year), AgeGroup, fill = `Pct difference`)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = sprintf("%+.1f%%", 100 * `Pct difference`)), size = 3.1) +
  scale_fill_gradient2(low = "#2a7ab0", mid = "white", high = "#e07b39", midpoint = 0,
                       labels = scales::percent) +
  scale_y_discrete(limits = rev) +
  labs(title = "WorldPop vs KNBS by 5-year age group (% difference)",
       subtitle = "Orange = WorldPop higher; blue = WorldPop lower", x = NULL, y = "Age group", fill = NULL)
p3 <- ggplot(by_group %>% pivot_longer(c(KNBS, WorldPop), names_to = "Source", values_to = "Women"),
             aes(Year, Women / 1e6, colour = Source)) +
  geom_line(linewidth = .8) + geom_point(size = 1.6) +
  facet_wrap(~ AgeGroup, ncol = 3, scales = "free_y") +
  scale_colour_manual(values = cols) +
  scale_x_continuous(breaks = years, labels = function(b) sprintf("'%02d", b %% 100)) +
  labs(title = "KNBS vs WorldPop by age group, 2025 and 2027", x = NULL, y = "Women (millions)", colour = NULL) +
  theme(legend.position = "top")
p4 <- ggplot(by_age %>%
               pivot_longer(c(KNBS, WorldPop), names_to = "Source", values_to = "Women"),
             aes(Age, Women / 1e3, colour = Source)) +
  geom_line(linewidth = .8) + facet_wrap(~ Year, ncol = 2) +
  scale_colour_manual(values = cols) + scale_x_continuous(breaks = seq(25, 65, 10)) +
  labs(title = "Single-year age profile: KNBS vs WorldPop",
       subtitle = "Both sources' 5-year groups split into single years with Sprague",
       x = "Age", y = "Women (thousands)", colour = NULL) + theme(legend.position = "top")
pngs <- c(t = "compare_total_2025_2027.png", h = "compare_pct_diff_heatmap.png",
          g = "compare_age_groups.png", a = "compare_single_age.png")
ggsave(file.path(out, pngs["t"]), p1, width = 10, height = 5.5, dpi = 150, bg = "white")
ggsave(file.path(out, pngs["h"]), p2, width = 10, height = 5.5, dpi = 150, bg = "white")
ggsave(file.path(out, pngs["g"]), p3, width = 11, height = 8, dpi = 150, bg = "white")
ggsave(file.path(out, pngs["a"]), p4, width = 11, height = 4.8, dpi = 150, bg = "white")

# ---- Excel ----
wb <- wb_workbook() |>
  wb_add_worksheet("By year") |> wb_add_data(x = by_year) |>
  wb_add_data(x = data.frame(Notes = notes), start_row = 13) |>
  wb_add_worksheet("Pct diff grid") |> wb_add_data(x = pct_grid) |>
  wb_add_worksheet("5-yr group x year") |> wb_add_data(x = by_group_out) |>
  wb_add_worksheet("Single age x year") |> wb_add_data(x = by_age) |>
  wb_add_worksheet("WorldPop 5yr raw") |>
  wb_add_data(x = wp5 %>% mutate(Women = round(Women)) %>%
                pivot_wider(names_from = Year, values_from = Women) %>%
                arrange(match(AgeGroup, all5))) |>
  wb_add_worksheet("Charts") |>
  wb_add_image(file = file.path(out, pngs["t"]), dims = "A1", width = 10, height = 5.5, units = "in") |>
  wb_add_image(file = file.path(out, pngs["h"]), dims = "A30", width = 10, height = 5.5, units = "in") |>
  wb_add_image(file = file.path(out, pngs["g"]), dims = "A59", width = 11, height = 8, units = "in") |>
  wb_add_image(file = file.path(out, pngs["a"]), dims = "A101", width = 11, height = 4.8, units = "in")
r <- function(cols, n) sprintf("%s2:%s%d", cols[1], cols[2], n + 1)
nyr <- nrow(by_year); ng <- nrow(by_group_out); na <- nrow(by_age)
wb <- wb |>
  wb_add_numfmt("By year", dims = r(c("B","D"), nyr), numfmt = "#,##0") |>
  wb_add_numfmt("By year", dims = r(c("E","E"), nyr), numfmt = "+0.0%;-0.0%") |>
  wb_add_numfmt("By year", dims = r(c("F","F"), nyr), numfmt = "#,##0") |>
  wb_add_numfmt("By year", dims = r(c("G","I"), nyr), numfmt = "0.0%") |>
  wb_add_numfmt("Pct diff grid", dims = r(c("B", LETTERS[1 + ny]), 9), numfmt = "+0.0%;-0.0%") |>
  wb_add_numfmt("5-yr group x year", dims = r(c("C","E"), ng), numfmt = "#,##0") |>
  wb_add_numfmt("5-yr group x year", dims = r(c("F","F"), ng), numfmt = "+0.0%;-0.0%") |>
  wb_add_numfmt("Single age x year", dims = r(c("E","G"), na), numfmt = "#,##0") |>
  wb_add_numfmt("Single age x year", dims = r(c("H","H"), na), numfmt = "+0.0%;-0.0%") |>
  wb_add_numfmt("WorldPop 5yr raw", dims = r(c("B", LETTERS[1 + ny]), 13), numfmt = "#,##0")
for (s in c("By year","Pct diff grid","5-yr group x year","Single age x year","WorldPop 5yr raw"))
  wb <- wb_set_col_widths(wb, s, cols = 1:12, widths = "auto")
wb_save(wb, file.path(out, "Kenya_women_25_65_KNBS_vs_WorldPop_2025_2027.xlsx"))
cat("Saved comparison workbook, CSV and", length(pngs), "charts to", out, "\n")
