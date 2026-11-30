## Plots for interrater_reliability_analysis.R's output -- run that script
## first (it writes outputs/Interrater_Reliability_Aggregated_Scores.csv,
## which this one reads).

this_file_dir <- (function() {
  args <- commandArgs(trailingOnly = FALSE)
  file_flag <- "--file="
  match <- grep(file_flag, args)
  if (length(match) > 0) {
    file_path <- gsub("~+~", " ", sub(file_flag, "", args[match]), fixed = TRUE)
    return(dirname(normalizePath(file_path)))
  }
  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    ctx_path <- rstudioapi::getActiveDocumentContext()$path
    if (nzchar(ctx_path)) return(dirname(normalizePath(ctx_path)))
  }
  getwd()
})()
setwd(this_file_dir)
source("config.R")

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(ggplot2); library(scales)
  library(lme4); library(lmerTest)
})

out_dir <- CONFIG$output_dir

colors_cema <- c("#27aae1", "#fe7501", "#084887", "#efca08", "#497048", "#006d77")
theme_cema <- theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(color = "grey35", size = 10.5),
    panel.grid.minor = element_blank(),
    axis.title = element_text(size = 11)
  )

agg_data <- readr::read_csv("outputs/Interrater_Reliability_Aggregated_Scores.csv", show_col_types = FALSE)
model <- lmer(AvgScore ~ 1 + (1 | Reference) + (1 | Reviewer), data = agg_data)

var_comp <- as.data.frame(VarCorr(model))
ref_var   <- var_comp$vcov[var_comp$grp == "Reference"]
rater_var <- var_comp$vcov[var_comp$grp == "Reviewer"]
res_var   <- attr(VarCorr(model), "sc")^2
n_raters  <- 9
icc_avg   <- ref_var / (ref_var + (rater_var + res_var) / n_raters)

## ============================================================
## Plot 1: Variance components breakdown
## ============================================================
vc_df <- data.frame(
  Component = c("Reference\n(true intervention differences)", "Reviewer\n(rater severity/leniency)", "Residual\n(unexplained)"),
  Variance = c(ref_var, rater_var, res_var)
) %>% mutate(pct = Variance / sum(Variance) * 100,
             Component = factor(Component, levels = Component[order(-Variance)]))

p1 <- ggplot(vc_df, aes(x = reorder(Component, Variance), y = Variance, fill = Component)) +
  geom_col(width = 0.6, show.legend = FALSE) +
  geom_text(aes(label = sprintf("%.3f (%.0f%%)", Variance, pct)), hjust = -0.1, size = 3.8) +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.25))) +
  scale_fill_manual(values = colors_cema) +
  labs(title = "Where the Disagreement Comes From",
       subtitle = "Variance components of the weighted score, mixed model (Reference + Reviewer random intercepts)",
       x = NULL, y = "Variance") +
  theme_cema
ggsave(file.path(out_dir, "icc_variance_components.png"), p1, width = 8.5, height = 5, dpi = 150)

## ============================================================
## Plot 2: ICC gauge / single-value summary bar (avg of 9 raters vs single rater)
## ============================================================
icc_single <- ref_var / (ref_var + rater_var + res_var)
icc_df <- data.frame(
  Metric = c("Single reviewer", "Average of 9 reviewers\n(panel consensus)"),
  ICC = c(icc_single, icc_avg)
) %>% mutate(Metric = factor(Metric, levels = Metric))

p2 <- ggplot(icc_df, aes(x = Metric, y = ICC, fill = Metric)) +
  geom_col(width = 0.55, show.legend = FALSE) +
  geom_text(aes(label = sprintf("%.2f", ICC)), vjust = -0.6, size = 5, fontface = "bold") +
  geom_hline(yintercept = c(0.5, 0.75), linetype = "dashed", color = "grey60") +
  annotate("text", x = 0.55, y = 0.52, label = "0.50 (moderate)", size = 3, hjust = 0, color = "grey40") +
  annotate("text", x = 0.55, y = 0.77, label = "0.75 (good)", size = 3, hjust = 0, color = "grey40") +
  scale_y_continuous(limits = c(0, 1), labels = number_format(accuracy = 0.1)) +
  scale_fill_manual(values = colors_cema[c(2,1)]) +
  labs(title = "Inter-rater Reliability (ICC)",
       subtitle = "Panel consensus (9-reviewer average) vs. a single reviewer",
       x = NULL, y = "ICC") +
  theme_cema
ggsave(file.path(out_dir, "icc_single_vs_panel.png"), p2, width = 7, height = 5.5, dpi = 150)

## ============================================================
## Plot 3: Reviewer severity/leniency (random effects, caterpillar plot)
## ============================================================
re_reviewer <- ranef(model, condVar = TRUE)$Reviewer
qq <- lme4::dotplot.ranef.mer(ranef(model, condVar = TRUE))$Reviewer
ranef_df <- as.data.frame(re_reviewer)
ranef_df$Reviewer <- rownames(re_reviewer)
se_df <- as.data.frame(attr(re_reviewer, "postVar"))
se_vals <- sqrt(sapply(1:dim(attr(re_reviewer,"postVar"))[3], function(i) attr(re_reviewer,"postVar")[,,i]))
ranef_df$se <- se_vals
names(ranef_df)[1] <- "effect"
ranef_df <- ranef_df %>%
  mutate(lower = effect - 1.96*se, upper = effect + 1.96*se) %>%
  arrange(effect) %>%
  mutate(Reviewer = factor(Reviewer, levels = Reviewer))

p3 <- ggplot(ranef_df, aes(x = Reviewer, y = effect)) +
  geom_hline(yintercept = 0, color = "grey50", linetype = "dashed") +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.2, color = colors_cema[3]) +
  geom_point(size = 3, color = colors_cema[1]) +
  coord_flip() +
  labs(title = "Reviewer Severity / Leniency",
       subtitle = "Random-effect deviation from panel mean (95% CI). Below 0 = stricter scorer, above 0 = more lenient.",
       x = NULL, y = "Deviation from panel mean score") +
  theme_cema
ggsave(file.path(out_dir, "icc_reviewer_severity.png"), p3, width = 9.5, height = 5.5, dpi = 150)

## ============================================================
## Plot 4: Distribution of scores by reviewer (boxplot)
## ============================================================
p4 <- ggplot(agg_data, aes(x = reorder(Reviewer, AvgScore, FUN = median), y = AvgScore, fill = Reviewer)) +
  geom_boxplot(show.legend = FALSE, outlier.size = 1, alpha = 0.85) +
  coord_flip() +
  scale_fill_manual(values = rep_len(colors_cema, n_distinct(agg_data$Reviewer))) +
  labs(title = "Distribution of Weighted Scores by Reviewer",
       subtitle = "Each box = one reviewer's scores across all references they rated",
       x = NULL, y = "Weighted average score") +
  theme_cema
ggsave(file.path(out_dir, "icc_reviewer_score_distribution.png"), p4, width = 8, height = 5.5, dpi = 150)

## ============================================================
## Plot 5: Reference-level spread (how much references vary vs within-reference rater spread)
## ============================================================
ref_summary <- agg_data %>%
  group_by(Reference) %>%
  summarise(mean_score = mean(AvgScore), sd_score = sd(AvgScore), n = n(), .groups = "drop") %>%
  arrange(mean_score) %>%
  mutate(Reference = factor(Reference, levels = Reference))

p5 <- ggplot(ref_summary, aes(x = Reference, y = mean_score)) +
  geom_errorbar(aes(ymin = mean_score - sd_score, ymax = mean_score + sd_score), width = 0, color = colors_cema[1], alpha = 0.6) +
  geom_point(size = 1.6, color = colors_cema[3]) +
  labs(title = "Reference-Level Mean Score (+/- SD) Across Reviewers",
       subtitle = "Sorted by mean weighted score -- wide bars indicate references reviewers disagreed on most",
       x = "Reference (sorted by mean score)", y = "Weighted average score") +
  theme_cema +
  theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())
ggsave(file.path(out_dir, "icc_reference_spread.png"), p5, width = 9, height = 5.5, dpi = 150)

cat("Saved 5 plots to:", out_dir, "\n")
