# Kenya women aged 25-65 (inclusive): 2019 Census + KNBS official projections 2020-2027
# Sources:
#   2019 KPHC Volume III Table 2.2 (single years by sex)          -> rKenyaCensus::V3_T2.2
#   KNBS 2019-based population projections, annual, 5-yr groups   -> kpp2019::pop1 (CRAN, CC BY 4.0)
# Single years of age: KNBS projects 5-year groups only, so each group is split into single years
#   with Sprague fifth-difference (middle-panel) multipliers - the standard demographic method.
#   Sprague preserves each 5-year total exactly, so 25-64 equals KNBS; age 65 comes from 65-69.
#   The same split is applied to 2019 Census 5-year groups ("2019 smoothed") because reported
#   single years are distorted by age heaping (spikes at ages ending in 0 and 5).
for (p in c("kpp2019", "rKenyaCensus")) if (!requireNamespace(p, quietly = TRUE))
  install.packages(p, repos = "https://cloud.r-project.org")
suppressMessages({library(rKenyaCensus); library(kpp2019); library(dplyr); library(tidyr)
  library(ggplot2); library(openxlsx2)})
out <- "Kenya_women_25_65"
years <- 2019:2027
groups <- c("25-29","30-34","35-39","40-44","45-49","50-54","55-59","60-64")
all5 <- c("0-4","5-9","10-14","15-19","20-24", groups, "65-69","70-74","75-79")
broad <- function(a) cut(a, c(24, 34, 44, 54, 65), labels = c("25-34","35-44","45-54","55-65"))

# Sprague middle-panel multipliers: rows = 1st..5th single year of group, cols = groups G-2..G+2
sprague <- matrix(c(-.0128, .0848, .1504, -.0240,  .0016,
                    -.0016, .0144, .2224, -.0416,  .0064,
                     .0064,-.0336, .2544, -.0336,  .0064,
                     .0064,-.0416, .2224,  .0144, -.0016,
                     .0016,-.0240, .1504,  .0848, -.0128), 5, byrow = TRUE)
stopifnot(all(abs(colSums(sprague) - c(0, 0, 1, 0, 0)) < 1e-12))
# v: named vector of 5-year counts covering 15-19..75-79; returns single ages 25..69
split_single <- function(v) {
  out <- unlist(lapply(c(groups, "65-69"), function(gname) {
    i <- match(gname, all5)
    as.vector(sprague %*% v[all5[(i - 2):(i + 2)]])
  }))
  data.frame(Age = 25:69, Women = out)
}

# ---- 2019 Census ----
x <- V3_T2.2
tot_f19 <- x$Female[x$Age == "Total"]
single <- x %>% filter(grepl("^[0-9]+$", Age)) %>% mutate(Age = as.integer(Age))
c5_19 <- setNames(x$Female[match(all5, x$Age)], all5)
sa19_reported <- single %>% filter(Age >= 25, Age <= 65) %>% transmute(Age, Women = Female)
sa19_smooth <- split_single(c5_19) %>% filter(Age <= 65)

# ---- KNBS projections 2020-2027 (national row) ----
k <- pop1 %>% filter(county == "Kenya", gender == "Female", year %in% years) %>%
  mutate(age = as.character(age))
# Single ages by year: 2019 = Census as reported; 2020-2027 = KNBS groups split by Sprague
single_long <- bind_rows(
  sa19_reported %>% mutate(Year = 2019L),
  bind_rows(lapply(2020:2027, function(y) {
    v <- k %>% filter(year == y); split_single(setNames(v$pop, v$age)) %>% mutate(Year = y)
  }))) %>% filter(Age <= 65) %>%
  mutate(AgeGroup = ifelse(Age == 65, "65", paste0(5 * (Age %/% 5), "-", 5 * (Age %/% 5) + 4)),
         BroadGroup = as.character(broad(Age)))
# Sprague check: single years re-sum to the KNBS 5-year totals
chk <- single_long %>% filter(Year > 2019, AgeGroup %in% groups) %>% group_by(Year, AgeGroup) %>%
  summarise(s = sum(Women), .groups = "drop") %>%
  inner_join(k %>% transmute(Year = year, AgeGroup = age, pop), by = c("Year", "AgeGroup"))
stopifnot(max(abs(chk$s - chk$pop)) < 1e-6)
stopifnot(all(single_long$Women > 0), nrow(single_long) == length(years) * 41)
knbs <- single_long %>% filter(Year > 2019) %>% group_by(Year, AgeGroup) %>%
  summarise(Women = sum(Women), .groups = "drop")
cen <- single_long %>% filter(Year == 2019) %>% group_by(Year, AgeGroup) %>%
  summarise(Women = sum(Women), .groups = "drop")
all_f <- bind_rows(data.frame(Year = 2019L, All_women = tot_f19),
                   k %>% filter(age == "All Ages") %>% transmute(Year = year, All_women = pop))

long <- bind_rows(cen, knbs) %>%
  mutate(AgeGroup = factor(AgeGroup, levels = c(groups, "65")), Women = round(Women),
         Source = ifelse(Year == 2019, "2019 Census (enumerated)", "KNBS projection")) %>%
  arrange(Year, AgeGroup)
# every year x age group must be present
stopifnot(nrow(long) == length(years) * 9, !anyNA(long$Women),
          setequal(unique(long$Year), years))

wide <- long %>% select(Year, AgeGroup, Women) %>%
  pivot_wider(names_from = AgeGroup, values_from = Women) %>%
  mutate(`Women 25-65` = rowSums(across(all_of(c(groups, "65")))),
         `Women 25-64` = rowSums(across(all_of(groups)))) %>%
  left_join(all_f %>% mutate(All_women = round(All_women)), by = "Year") %>%
  mutate(`Share of all women` = `Women 25-65` / All_women,
         `Annual change` = `Women 25-65` - lag(`Women 25-65`),
         `Annual growth %` = `Women 25-65` / lag(`Women 25-65`) - 1,
         Source = ifelse(Year == 2019, "2019 Census", "KNBS projection")) %>%
  rename(`All women` = All_women, `65 (est.)` = `65`)
print(as.data.frame(wide[, c("Year","Women 25-64","65 (est.)","Women 25-65","All women",
                             "Share of all women","Annual growth %")]))

# Age-group x year table (years as columns) for reading across time
grp_by_year <- long %>% select(Year, AgeGroup, Women) %>%
  pivot_wider(names_from = Year, values_from = Women) %>%
  mutate(AgeGroup = as.character(AgeGroup))
grp_by_year <- bind_rows(grp_by_year, grp_by_year %>% summarise(AgeGroup = "Total 25-65",
                                                               across(-AgeGroup, sum)))

# Single age x year (years as columns), plus smoothed 2019 for comparison
single_wide <- single_long %>% mutate(Women = round(Women)) %>%
  select(Age, AgeGroup, BroadGroup, Year, Women) %>%
  pivot_wider(names_from = Year, values_from = Women) %>%
  rename(`2019 Census (reported)` = `2019`) %>%
  mutate(`2019 smoothed (Sprague)` = round(sa19_smooth$Women), .after = `2019 Census (reported)`)
single_wide <- bind_rows(single_wide %>% mutate(Age = as.character(Age)),
  single_wide %>% summarise(Age = "Total 25-65", across(where(is.numeric), sum)))
# Broad 10-year categories x year
broad_by_year <- single_long %>% group_by(BroadGroup, Year) %>%
  summarise(Women = round(sum(Women)), .groups = "drop") %>%
  pivot_wider(names_from = Year, values_from = Women)
broad_by_year <- bind_rows(broad_by_year,
  broad_by_year %>% summarise(BroadGroup = "Total 25-65", across(-BroadGroup, sum)))
print(as.data.frame(broad_by_year))

# ---- Counties 2020-2027 (KNBS county rows; age 65 via Sprague, as nationally) ----
cty <- pop1 %>% filter(county != "Kenya", gender == "Female", year %in% 2020:2027,
                       as.character(age) %in% all5) %>%
  group_by(County = as.character(county), year) %>%
  summarise(Women = round(sum(split_single(setNames(pop, as.character(age)))$Women[1:41])),
            .groups = "drop") %>%
  pivot_wider(names_from = year, values_from = Women) %>% arrange(desc(`2027`))
stopifnot(nrow(cty) == 47, !anyNA(cty))

# ---- Comparison with earlier methods for 2026 ----
N19 <- wide$`Women 25-65`[wide$Year == 2019]
cmp <- data.frame(
  Method = c("KNBS official projection", "2019 Census x 1.0198^7 (flat 1.98% growth)",
             "Cohort upper bound (women aged 18-58 in 2019, no deaths)"),
  Women_25_65_2026 = c(wide$`Women 25-65`[wide$Year == 2026], round(N19 * 1.0198^7),
                       sum(single$Female[single$Age >= 18 & single$Age <= 58])))
print(cmp)

summ <- data.frame(
  Measure = c("Women aged 25-65, 2019 Census", "Women aged 25-65, 2026 (KNBS)",
              "Women aged 25-65, 2027 (KNBS)", "Growth 2019-2027",
              "Age 65 in 2027 (Sprague)", "Age 65 in 2019, reported vs smoothed"),
  Value = c(N19, wide$`Women 25-65`[wide$Year == 2026], wide$`Women 25-65`[wide$Year == 2027],
            wide$`Women 25-65`[wide$Year == 2027] / N19 - 1,
            round(single_long$Women[single_long$Year == 2027 & single_long$Age == 65]),
            sprintf("%s vs %s", format(sa19_reported$Women[41], big.mark = ","),
                    format(round(sa19_smooth$Women[41]), big.mark = ","))))
notes <- c(
  "2019 = Census enumerated count (Vol. III Table 2.2). 2020-2027 = KNBS official cohort-component projections (kpp2019::pop1, national 'Kenya' rows).",
  "KNBS 2020 base is adjusted for census under-count and ageing, so 2019->2020 is a series break, not one year of growth.",
  "Single years of age 2020-2027 = KNBS 5-year groups split with Sprague multipliers; they re-sum exactly to KNBS group totals.",
  "2019 single years are given as reported (official, but heaped at ages ending 0/5) and Sprague-smoothed for comparison with later years.",
  "Women 25-64 is exact KNBS; the single year 65 comes from splitting 65-69 (about 0.7% of the total).",
  "County rows in KNBS do not sum exactly to the national row after 2020 (gap up to ~0.3%); national figures use the Kenya row.",
  "KNBS figures are fractional model outputs; rounded to whole persons here.")

# ---- Charts (every year labelled) ----
theme_set(theme_minimal(base_size = 12))
blue <- "#2a7ab0"; orange <- "#e07b39"
tot <- wide %>% select(Year, Total = `Women 25-65`, Source)
p_tot <- ggplot(tot, aes(Year, Total / 1e6)) +
  geom_line(colour = blue, linewidth = 1) +
  geom_point(aes(colour = Source), size = 3) +
  geom_text(aes(label = sprintf("%.2fM", Total / 1e6)), vjust = -1.1, size = 3.4) +
  scale_colour_manual(values = c("2019 Census" = orange, "KNBS projection" = blue)) +
  scale_x_continuous(breaks = years) +
  scale_y_continuous(limits = c(8.5, 12.2)) +
  labs(title = "Kenyan women aged 25-65, 2019-2027",
       subtitle = "2019 Census count, then KNBS official projections (age 65 split from 65-69 by Sprague)",
       x = NULL, y = "Women (millions)", colour = NULL) +
  theme(legend.position = "top")
p_grp <- ggplot(long, aes(Year, Women / 1e6)) +
  geom_col(aes(fill = Year == 2019), width = .75, show.legend = FALSE) +
  geom_text(aes(label = sprintf("%.2f", Women / 1e6)), vjust = -.3, size = 2.4) +
  scale_fill_manual(values = c(blue, orange)) +
  facet_wrap(~ AgeGroup, ncol = 3, scales = "free_y",
             labeller = labeller(AgeGroup = function(a) ifelse(a == "65", "65 (est.)", a))) +
  scale_x_continuous(breaks = years, labels = function(b) sprintf("'%02d", b %% 100)) +
  scale_y_continuous(expand = expansion(mult = c(0, .2))) +
  labs(title = "Kenyan women aged 25-65 by age group, 2019-2027 (millions)",
       subtitle = "Orange = 2019 Census; blue = KNBS projection", x = NULL, y = "Women (millions)")
p_cty <- ggplot(cty, aes(reorder(County, `2027`), `2027` / 1e3)) +
  geom_col(fill = blue, width = .75) +
  geom_text(aes(label = format(`2027`, big.mark = ",")), hjust = -.1, size = 2.6) +
  coord_flip() + scale_y_continuous(expand = expansion(mult = c(0, .15))) +
  labs(title = "Women aged 25-65 by county, 2027 (KNBS projection)", x = NULL, y = "Women (thousands)")
p_sa <- ggplot(single_long %>% filter(Year > 2019), aes(Age, Women / 1e3, colour = Year, group = Year)) +
  geom_line(linewidth = .8) +
  geom_point(data = single_long %>% filter(Year == 2019), colour = "grey60", size = 1.2) +
  scale_colour_gradient(low = "#bcd7ea", high = "#0b3d63", breaks = 2020:2027) +
  scale_x_continuous(breaks = seq(25, 65, 5)) +
  labs(title = "Kenyan women by single year of age, 2019-2027",
       subtitle = "Lines = KNBS projections split by Sprague (2020-2027); grey dots = 2019 Census as reported",
       x = "Age (years)", y = "Women (thousands)", colour = "Year") +
  guides(colour = guide_legend(reverse = TRUE))
w19 <- single %>% filter(Age >= 25, Age <= 65)
p_single <- ggplot(w19, aes(Age, Female / 1e3)) +
  geom_col(aes(fill = Age %% 10 == 0), width = .85, show.legend = FALSE) +
  scale_fill_manual(values = c(blue, orange)) + scale_x_continuous(breaks = seq(25, 65, 5)) +
  labs(title = "Kenyan women aged 25-65 by single year of age, 2019 Census",
       subtitle = "Orange = ages ending in 0: spikes show age heaping", x = "Age (years)", y = "Women (thousands)")
pngs <- c(total = "women_25_65_trend_2019_2027.png", groups = "women_25_65_groups_2019_2027.png",
          county = "women_25_65_county_2027.png", single = "women_25_65_single_age_2019.png",
          sa = "women_25_65_single_age_2019_2027.png")
ggsave(file.path(out, pngs["total"]), p_tot, width = 10, height = 5.5, dpi = 150, bg = "white")
ggsave(file.path(out, pngs["groups"]), p_grp, width = 11, height = 8, dpi = 150, bg = "white")
ggsave(file.path(out, pngs["county"]), p_cty, width = 9, height = 11, dpi = 150, bg = "white")
ggsave(file.path(out, pngs["single"]), p_single, width = 9, height = 5.5, dpi = 150, bg = "white")
ggsave(file.path(out, pngs["sa"]), p_sa, width = 10, height = 6, dpi = 150, bg = "white")
unlink(file.path(out, c("women_25_65_age_groups.png", "women_25_65_single_age.png",
                        "women_25_65_projection.png", "Kenya_women_25_65_2019.xlsx")))

# ---- Excel ----
cty_out <- cty %>% bind_rows(cty %>% summarise(County = "Sum of counties", across(-County, sum)))
wb <- wb_workbook() |>
  wb_add_worksheet("Summary") |> wb_add_data(x = summ) |>
  wb_add_data(x = cmp, start_row = 9) |>
  wb_add_data(x = data.frame(Notes = notes), start_row = 14) |>
  wb_add_worksheet("By year") |> wb_add_data(x = wide) |>
  wb_add_worksheet("Single age x year") |> wb_add_data(x = single_wide) |>
  wb_add_worksheet("Age group x year") |> wb_add_data(x = grp_by_year) |>
  wb_add_worksheet("Broad group x year") |> wb_add_data(x = broad_by_year) |>
  wb_add_worksheet("Long format") |>
  wb_add_data(x = single_long %>% mutate(Women = round(Women),
    Source = ifelse(Year == 2019, "2019 Census (reported)", "KNBS projection, Sprague split")) %>%
    select(Year, Age, AgeGroup, BroadGroup, Women, Source)) |>
  wb_add_worksheet("County x year") |> wb_add_data(x = cty_out) |>
  wb_add_worksheet("Census 2019 single age") |>
  wb_add_data(x = w19 %>% transmute(Age, Women = Female, Pct = Female / sum(Female))) |>
  wb_add_worksheet("Charts") |>
  wb_add_image(file = file.path(out, pngs["total"]), dims = "A1", width = 10, height = 5.5, units = "in") |>
  wb_add_image(file = file.path(out, pngs["groups"]), dims = "A30", width = 11, height = 8, units = "in") |>
  wb_add_image(file = file.path(out, pngs["county"]), dims = "A72", width = 9, height = 11, units = "in") |>
  wb_add_image(file = file.path(out, pngs["single"]), dims = "A130", width = 9, height = 5.5, units = "in") |>
  wb_add_image(file = file.path(out, pngs["sa"]), dims = "A160", width = 10, height = 6, units = "in")
wb <- wb |>
  wb_add_numfmt("Summary", dims = "B2:B4", numfmt = "#,##0") |>
  wb_add_numfmt("Summary", dims = "B5", numfmt = "0.0%") |>
  wb_add_numfmt("Summary", dims = "B6:B7", numfmt = "0.0000") |>
  wb_add_numfmt("Summary", dims = "B10:B12", numfmt = "#,##0") |>
  wb_add_numfmt("By year", dims = "B2:N10", numfmt = "#,##0") |>
  wb_add_numfmt("By year", dims = "O2:O10", numfmt = "0.0%") |>
  wb_add_numfmt("By year", dims = "P2:P10", numfmt = "#,##0") |>
  wb_add_numfmt("By year", dims = "Q2:Q10", numfmt = "0.00%") |>
  wb_add_numfmt("Age group x year", dims = "B2:J11", numfmt = "#,##0") |>
  wb_add_numfmt("Long format", dims = "E2:E370", numfmt = "#,##0") |>
  wb_add_numfmt("Single age x year", dims = "D2:M43", numfmt = "#,##0") |>
  wb_add_numfmt("Broad group x year", dims = "B2:J6", numfmt = "#,##0") |>
  wb_add_numfmt("County x year", dims = "B2:I49", numfmt = "#,##0") |>
  wb_add_numfmt("Census 2019 single age", dims = "B2:B42", numfmt = "#,##0") |>
  wb_add_numfmt("Census 2019 single age", dims = "C2:C42", numfmt = "0.0%")
for (s in c("Summary","By year","Single age x year","Age group x year","Broad group x year",
           "Long format","County x year","Census 2019 single age"))
  wb <- wb_set_col_widths(wb, s, cols = 1:18, widths = "auto")
wb_save(wb, file.path(out, "Kenya_women_25_65_2019_2027.xlsx"))
cat("Saved workbook and", length(pngs), "charts to", out, "\n")
