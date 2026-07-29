# ===== 03_result_tables.R =====
# Builds formatted gt() result tables from obj2_results / obj3_results,
# in the style of Francisco GitHub template (title, subtitle, source note,
# 4 model columns side by side).

library(dplyr)
library(tidyr)
library(gt)
library(flextable)

path_tables <- "D:/OneDrive/Desktop/SABE_Analysis/outputs"

obj2_results <- readRDS(file.path(path_tables, "obj2_results.rds"))
obj3_results <- readRDS(file.path(path_tables, "obj3_results.rds"))

# Readable predictor labels
ace_pred_labels <- c(
  "low_childhood_sepYes"      = "Low childhood SEP (vs No)",
  "emotional_abuseYes"        = "Emotional abuse (vs No)",
  "poor_childhood_healthYes"  = "Poor childhood health (vs No)",
  "childhood_hungerYes"       = "Childhood hunger (vs No)",
  "domestic_violenceYes"      = "Domestic violence (vs No)",
  "childhood_migrationYes"    = "Childhood migration (vs No)",
  "aces_score_catACE 1"       = "ACE 1 (vs ACE 0)",
  "aces_score_catACE 2"       = "ACE 2 (vs ACE 0)",
  "aces_score_catACE 3"       = "ACE 3 (vs ACE 0)",
  "aces_score_catACE 4+"      = "ACE 4+ (vs ACE 0)",
  "aces_numeric"              = "Cumulative ACE score (per 1 ACE)"
)

exposure_group_labels <- c(
  "low_childhood_sep"    = "Low childhood SEP",
  "emotional_abuse"      = "Emotional abuse",
  "poor_childhood_health"= "Poor childhood health",
  "childhood_hunger"     = "Childhood hunger",
  "domestic_violence"    = "Domestic violence",
  "childhood_migration"  = "Childhood migration",
  "aces_score_cat"       = "Cumulative ACE score (categorical)",
  "aces_numeric"         = "Cumulative ACE score (continuous)"
)

# ---- helper: format one results df into a wide gt-ready table ----
make_wide <- function(res, is_logistic = TRUE) {
  res %>%
    mutate(
      OR_CI = if (is_logistic) {
        sprintf("%.2f (%.2f-%.2f)", estimate_exp, conf.low_exp, conf.high_exp)
      } else {
        sprintf("%.3f (%.3f-%.3f)", estimate_exp, conf.low_exp, conf.high_exp)
      },
      p_fmt = ifelse(p.value < 0.001, "<0.001", sprintf("%.3f", p.value)),
      Result = paste0(OR_CI, "; p=", p_fmt),
      Model = factor(model, levels = c("Model 1","Model 2","Model 3","Model 4"))
    ) %>%
    select(Predictor, Model, Result) %>%
    pivot_wider(names_from = Model, values_from = Result)
}

# =========================================================
# TABLE 1: Objective 2 - ACEs -> cognitive / functional impairment
# =========================================================
build_obj2_table <- function(outcome_name, outcome_pretty) {
  res <- obj2_results %>%
    filter(outcome == outcome_name,
           exposure %in% names(exposure_group_labels)) %>%
    mutate(Predictor = ace_pred_labels[term]) %>%
    filter(!is.na(Predictor)) %>%
    arrange(match(term, names(ace_pred_labels)))
  
  wide <- make_wide(res, is_logistic = TRUE)
  
  wide %>%
    gt() %>%
    tab_header(
      title = md(paste0("**Association between adverse childhood experiences and ", outcome_pretty, "**")),
      subtitle = md("Odds ratios (95% CI) from sequential logistic regression models")
    ) %>%
    tab_spanner(label = "OR (95% CI); p-value",
                columns = c(`Model 1`,`Model 2`,`Model 3`,`Model 4`)) %>%
    tab_source_note(md(paste0(
      "**Abbreviations:** ACE, adverse childhood experience; CI, confidence interval; OR, odds ratio; SEP, socioeconomic position. ",
      "Model 1 was unadjusted. Model 2 adjusted for age, sex, and ethnicity. ",
      "Model 3 additionally adjusted for childhood SEP, adult SEP, and education. ",
      "Model 4 additionally adjusted for smoking, alcohol use, and physical inactivity."
    ))) %>%
    tab_options(table.font.size = 11, heading.title.font.size = 14,
                column_labels.font.weight = "bold", table.width = pct(100))
}

table_cog <- build_obj2_table("cognitive_impairment", "cognitive impairment")
table_fun <- build_obj2_table("functional_impairment", "functional impairment")

# =========================================================
# TABLE 2: Objective 3 - BAA (continuous + binary) -> impairment
# =========================================================
baa_pred_labels <- c(
  "kdm_advance"                       = "KDM acceleration (per 1 year)",
  "KDM_accelerated_agingYes"          = "KDM accelerated aging (vs No)",
  "phenoage_advance"                  = "PhenoAge acceleration (per 1 year)",
  "Phenotypic_accelerated_agingYes"   = "PhenoAge accelerated aging (vs No)"
)

build_obj3_table <- function(outcome_name, outcome_pretty) {
  res <- obj3_results %>%
    filter(outcome == outcome_name,
           exposure_label %in% c("KDM acceleration (continuous)",
                                 "KDM accelerated aging (Y/N)",
                                 "PhenoAge acceleration (continuous)",
                                 "PhenoAge accelerated aging (Y/N)")) %>%
    mutate(Predictor = baa_pred_labels[term]) %>%
    filter(!is.na(Predictor)) %>%
    arrange(match(term, names(baa_pred_labels)))
  
  wide <- make_wide(res, is_logistic = TRUE)
  
  wide %>%
    gt() %>%
    tab_header(
      title = md(paste0("**Association between biological age acceleration and ", outcome_pretty, "**")),
      subtitle = md("Odds ratios (95% CI) from sequential logistic regression models")
    ) %>%
    tab_spanner(label = "OR (95% CI); p-value",
                columns = c(`Model 1`,`Model 2`,`Model 3`,`Model 4`)) %>%
    tab_source_note(md(paste0(
      "**Abbreviations:** CI, confidence interval; KDM, Klemera-Doubal method; OR, odds ratio. ",
      "Model 1 was unadjusted. Model 2 adjusted for age, sex, and ethnicity. ",
      "Model 3 additionally adjusted for childhood SEP, adult SEP, and education. ",
      "Model 4 additionally adjusted for smoking, alcohol use, and physical inactivity."
    ))) %>%
    tab_options(table.font.size = 11, heading.title.font.size = 14,
                column_labels.font.weight = "bold", table.width = pct(100))
}

table_baa_cog <- build_obj3_table("cognitive_impairment", "cognitive impairment")
table_baa_fun <- build_obj3_table("functional_impairment", "functional impairment")

# ---- Save all four as Word documents ----
gtsave(table_cog,     file.path(path_tables, "Table_ACE_cognitive.docx"))
gtsave(table_fun,     file.path(path_tables, "Table_ACE_functional.docx"))
gtsave(table_baa_cog, file.path(path_tables, "Table_BAA_cognitive.docx"))
gtsave(table_baa_fun, file.path(path_tables, "Table_BAA_functional.docx"))

cat("All four result tables saved to outputs/\n")

# print one to check
table_fun