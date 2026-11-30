# Flow diagram per ICD-11 condition, one figure per intervention
# Source: Outputs/Specialized_Surgeries_Filled_20261015/package_condition_estimates_long.csv
library(readr); library(dplyr); library(ggplot2); library(stringr)

colors_cema <- c("#27aae1", "#fe7501", "#084887", "#efca08", "#497048", "#006d77")
in_dir  <- "Outputs/Specialized_Surgeries_Filled_20261015"
out_dir <- file.path(in_dir, "Flow_Diagrams")
dir.create(out_dir, showWarnings = FALSE)

d <- read_csv(file.path(in_dir, "package_condition_estimates_long.csv"), show_col_types = FALSE)
cond <- d %>% filter(rowtype == "Condition") %>%
  mutate(
    sb = coalesce(sb, 1),
    base = tri * pb * sb,                 # triangulated x % needing surgery x procedure share
    lo   = tri_lo * pl * coalesce(sl, 1),
    hi   = tri_hi * ph * coalesce(sh, 1)
  )

fmt <- function(x, d = 0) ifelse(is.na(x), "n/a", formatC(x, format = "f", digits = d, big.mark = ","))
fmt1 <- function(x) ifelse(is.na(x), "n/a", ifelse(x < 10, fmt(x, 1), fmt(x, 0)))
pct <- function(x) ifelse(is.na(x), "n/a", paste0(round(100 * x), "%"))
wrap <- function(x, w) str_wrap(x, w)

boxes_for <- function(r, y) {
  tibble(
    x = 1:7, y = y,
    head = c("KHIS tracker\n(4 yrs, 2022-25)", "Unadjusted\ncases/yr", "Adjusted range\nM1b | Bayesian",
             "Triangulated\ncases/yr", "x % needing\nsurgery", "x procedure\nshare", "TARGET\nper year"),
    val = c(fmt(r$obs4), fmt1(r$a_unadj), paste0(fmt1(r$a_m1b), " | ", fmt1(r$a_m7)),
            fmt1(r$tri), pct(r$pb), pct(r$sb), fmt1(r$base)),
    sub = c("", "", "", paste0(r$tri_src, "\n95% CI ", fmt1(r$tri_lo), "-", fmt1(r$tri_hi)),
            paste0("range ", pct(r$pl), "-", pct(r$ph), "\ngrade ", str_sub(r$grade, 1, 1)),
            "", paste0("range ", fmt1(r$lo), "-", fmt1(r$hi))),
    fill = c(colors_cema[1], colors_cema[1], colors_cema[1], colors_cema[3], colors_cema[4], colors_cema[4], colors_cema[2]),
    txt  = c("black", "black", "black", "white", "black", "black", "black")
  )
}

plot_intervention <- function(df, title) {
  n <- nrow(df); bw <- 0.84; bh <- 0.62
  bx <- bind_rows(lapply(seq_len(n), function(i) boxes_for(df[i, ], n - i + 1)))
  lab <- tibble(y = n:1,
    t = wrap(paste0(df$entered, "  ", df$disease, ifelse(df$incl == 0, "  [not counted in parent total]", "")), 80))
  ar <- tibble(x = rep(1:6 + bw / 2, n), xend = rep(2:7 - bw / 2, n), y = rep(n:1, each = 6))
  ggplot() +
    geom_text(data = lab, aes(x = 0.55, y = y + 0.52, label = t), hjust = 0, size = 3.4, fontface = "bold", colour = colors_cema[3]) +
    geom_segment(data = ar, aes(x = x, xend = xend, y = y, yend = y), linewidth = 0.5, colour = "grey35",
                 arrow = arrow(length = unit(0.12, "cm"), type = "closed")) +
    geom_tile(data = bx, aes(x, y, fill = I(fill)), width = bw, height = bh, colour = "grey30", linewidth = 0.3) +
    geom_text(data = bx, aes(x, y + 0.2, label = head, colour = I(txt)), size = 2.1, lineheight = 0.85) +
    geom_text(data = bx, aes(x, y - 0.02, label = val, colour = I(txt)), size = 3.4, fontface = "bold") +
    geom_text(data = bx, aes(x, y - 0.22, label = sub, colour = I(txt)), size = 1.9, lineheight = 0.85) +
    scale_y_continuous(limits = c(0.4, n + 0.8)) + scale_x_continuous(limits = c(0.5, 7.5)) +
    labs(title = wrap(title, 110),
         caption = "Target = triangulated cases/yr (higher of M1b and Bayesian) x % needing surgery (literature, base) x share receiving this procedure. Evidence grade: A Kenyan, B LMIC, C high-income, D judgement.") +
    theme_void() +
    theme(plot.title = element_text(face = "bold", size = 12, colour = colors_cema[3], margin = margin(b = 6)),
          plot.caption = element_text(size = 7, colour = "grey30", hjust = 0, margin = margin(t = 6)),
          plot.margin = margin(10, 12, 8, 12), plot.background = element_rect(fill = "white", colour = NA))
}

ints <- cond %>% distinct(tab, intervention) %>% arrange(tab, intervention)
pdf(file.path(out_dir, "All_Condition_Flow_Diagrams.pdf"), width = 15, onefile = TRUE)
invisible(lapply(seq_len(nrow(ints)), function(k) {
  df <- cond %>% filter(tab == ints$tab[k], intervention == ints$intervention[k])
  p <- plot_intervention(df, paste0(ints$tab[k], ": ", ints$intervention[k]))
  h <- 1.25 * nrow(df) + 1.2
  fn <- sprintf("%s_%02d_%s.png", ints$tab[k], k, str_sub(str_replace_all(ints$intervention[k], "[^A-Za-z0-9]+", "_"), 1, 50))
  ggsave(file.path(out_dir, fn), p, width = 15, height = h, dpi = 150, bg = "white")
  grDevices::dev.control("enable")
  print(p)
}))
dev.off()
