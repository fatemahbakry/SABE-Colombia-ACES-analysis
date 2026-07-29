# ===== 05_forest_plots.R =====
# Forest plots of Model 4 (fully adjusted) regression results using forestploter.
# Reads obj2_results.rds and obj3_results.rds produced by 02_regression_models.R.

library(dplyr)
library(grid)
library(forestploter)

path_tables <- "D:/OneDrive/Desktop/SABE_Analysis/outputs"
dir.create(file.path(path_tables, "forest_plots"), showWarnings = FALSE)

obj2_results <- readRDS(file.path(path_tables, "obj2_results.rds"))
obj3_results <- readRDS(file.path(path_tables, "obj3_results.rds"))

ace_labels <- c(
  "low_childhood_sepYes"     = "Low childhood SEP",
  "emotional_abuseYes"       = "Emotional abuse",
  "poor_childhood_healthYes" = "Poor childhood health",
  "childhood_hungerYes"      = "Childhood hunger",
  "domestic_violenceYes"     = "Domestic violence",
  "childhood_migrationYes"   = "Childhood migration",
  "aces_score_catACE 1"      = "ACE 1 (vs ACE 0)",
  "aces_score_catACE 2"      = "ACE 2 (vs ACE 0)",
  "aces_score_catACE 3"      = "ACE 3 (vs ACE 0)",
  "aces_score_catACE 4+"     = "ACE 4+ (vs ACE 0)",
  "aces_numeric"             = "Cumulative ACE (per 1)"
)

make_forest <- function(res, outcome_name, title_txt, filename) {
  d <- res %>%
    filter(outcome == outcome_name, model == "Model 4") %>%
    mutate(Predictor = ace_labels[term]) %>%
    filter(!is.na(Predictor)) %>%
    arrange(match(term, names(ace_labels)))

  plot_df <- data.frame(
    Predictor = d$Predictor,
    ` ` = paste(rep(" ", 22), collapse = " "),
    `OR (95% CI)` = sprintf("%.2f (%.2f-%.2f)", d$estimate_exp, d$conf.low_exp, d$conf.high_exp),
    `p` = ifelse(d$p.value < 0.001, "<0.001", sprintf("%.3f", d$p.value)),
    check.names = FALSE
  )

  tm <- forest_theme(base_size = 10, ci_pch = 16, ci_col = "#2166ac", ci_lwd = 1.6,
                     refline_lty = "dashed", refline_col = "grey40")

  p <- forest(plot_df, est = d$estimate_exp, lower = d$conf.low_exp, upper = d$conf.high_exp,
              ci_column = 2, ref_line = 1, xlim = c(0.3, 3.5), ticks_at = c(0.5, 1, 2, 3),
              arrow_lab = c("Lower odds", "Higher odds"), title = title_txt, theme = tm)

  png(file.path(path_tables, "forest_plots", filename), res = 300, width = 8, height = 6, units = "in")
  plot(p); dev.off()
  p
}

make_forest(obj2_results, "cognitive_impairment",
            "Adverse Childhood Experiences and Cognitive Impairment", "forest_ACE_cognitive.png")
make_forest(obj2_results, "functional_impairment",
            "Adverse Childhood Experiences and Functional Impairment", "forest_ACE_functional.png")

baa_labels <- c(
  "kdm_advance"                     = "KDM accel. (per 1 yr)",
  "KDM_accelerated_agingYes"        = "KDM accelerated (Y/N)",
  "phenoage_advance"                = "PhenoAge accel. (per 1 yr)",
  "Phenotypic_accelerated_agingYes" = "PhenoAge accelerated (Y/N)"
)
baa_wanted <- c("KDM acceleration (continuous)","KDM accelerated aging (Y/N)",
                "PhenoAge acceleration (continuous)","PhenoAge accelerated aging (Y/N)")

baa_cog <- obj3_results %>%
  filter(model == "Model 4", outcome == "cognitive_impairment", exposure_label %in% baa_wanted) %>%
  mutate(Predictor = baa_labels[term]) %>% filter(!is.na(Predictor)) %>% arrange(match(term, names(baa_labels)))
baa_fun <- obj3_results %>%
  filter(model == "Model 4", outcome == "functional_impairment", exposure_label %in% baa_wanted) %>%
  mutate(Predictor = baa_labels[term]) %>% filter(!is.na(Predictor)) %>% arrange(match(term, names(baa_labels)))

plot_df_baa <- data.frame(
  Predictor = baa_cog$Predictor,
  `Cognitive` = paste(rep(" ", 20), collapse = " "),
  `Functional` = paste(rep(" ", 20), collapse = " "),
  check.names = FALSE
)

tm2 <- forest_theme(base_size = 10, ci_pch = 16, ci_col = "#2166ac",
                    refline_lty = "dashed", refline_col = "grey40")

p_baa <- forest(plot_df_baa,
                est = list(baa_cog$estimate_exp, baa_fun$estimate_exp),
                lower = list(baa_cog$conf.low_exp, baa_fun$conf.low_exp),
                upper = list(baa_cog$conf.high_exp, baa_fun$conf.high_exp),
                ci_column = c(2, 3), ref_line = 1, xlim = c(0.7, 1.6),
                ticks_at = c(0.8, 1, 1.2, 1.4),
                title = "Biological Age Acceleration and Impairment Outcomes",
                theme = tm2)

png(file.path(path_tables, "forest_plots", "forest_BAA_both.png"), res = 300, width = 9, height = 4, units = "in")
plot(p_baa); dev.off()

cat("Forest plots regenerated.
")

