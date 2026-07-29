# ===== 02_regression_models.R =====
# Rebuilt to match Francisco GitHub template exactly:
# https://github.com/jaaponte15/biological_age_arthritis
#
# Model 1 - Crude: unadjusted
# Model 2 - Sociodemographic: + age, sex, ethnicity
# Model 3 - Socioeconomic: + childhood SEP, adult SEP, education
# Model 4 - Lifestyle: + smoking, alcohol, physical inactivity
#
# NOTE: residence_area and bmi_category are NOT in these 4 core models,
# matching the template exactly. Confirm with your supervisor whether
# residence_area should be added (your brief mentions it, the template does not).
#
# Objective 2: ACE exposure (single items + cumulative score) -> cognitive
#              impairment, functional impairment, biological age acceleration
# Objective 3: BAA exposure (KDM / PhenoAge acceleration) -> cognitive
#              impairment, functional impairment

library(dplyr)
library(tidyr)
library(broom)
library(gt)
library(flextable)

path_base   <- "C:/Users/fatma/Desktop"
path_tables <- "D:/OneDrive/Desktop/SABE_Analysis/outputs"
dir.create(path_tables, showWarnings = FALSE, recursive = TRUE)

df <- readRDS(file.path(path_base, "tabla1_data_analysis_dataset.rds"))
df$aces_score_cat <- factor(df$aces_score, ordered = FALSE)
df$aces_score_cat <- relevel(df$aces_score_cat, ref = "ACE 0")

# Set reference groups per supervisor's specification
# (reference = most-advantaged / lowest-risk group)
df$sex <- relevel(factor(df$sex), ref = "Male")
df$ethnicity <- relevel(factor(df$ethnicity), ref = "White")
df$smoking_status <- relevel(factor(df$smoking_status), ref = "Never smoked")
df$alcohol_use_binary <- relevel(factor(df$alcohol_use_binary), ref = "No")
df$physical_inactivity <- relevel(factor(df$physical_inactivity), ref = "No")
df$adult_sep <- relevel(factor(df$adult_sep), ref = "High")
df$low_childhood_sep <- relevel(factor(df$low_childhood_sep), ref = "No")

run_four_models <- function(data, exposure, outcome, family = "logistic") {
  strip_dup <- function(covars) setdiff(covars, exposure)
  blocks <- list(
    "Model 1" = character(0),
    "Model 2" = strip_dup(sociodem_covars),
    "Model 3" = strip_dup(ses_covars),
    "Model 4" = strip_dup(lifestyle_covars)
  )
  purrr::map_dfr(names(blocks), function(mname) {
    covars <- blocks[[mname]]
    rhs <- if (length(covars) == 0) exposure else paste(exposure, "+", paste(covars, collapse = " + "))
    formula_str <- paste(outcome, "~", rhs)
    fit <- if (family == "logistic") {
      glm(as.formula(formula_str), data = data, family = binomial(link = "logit"))
    } else {
      lm(as.formula(formula_str), data = data)
    }
    est <- broom::tidy(fit, conf.int = FALSE)
    ci <- confint.default(fit) %>% as.data.frame()
    ci$term <- rownames(ci)
    names(ci)[1:2] <- c("conf.low", "conf.high")
    est %>%
      left_join(ci, by = "term") %>%
      filter(str_starts_dplyr(term, exposure)) %>%
      mutate(
        estimate_exp = if (family == "logistic") exp(estimate) else estimate,
        conf.low_exp = if (family == "logistic") exp(conf.low) else conf.low,
        conf.high_exp = if (family == "logistic") exp(conf.high) else conf.high,
        model = mname, exposure = exposure, outcome = outcome
      )
  })
}

single_ace_items <- c("low_childhood_sep", "emotional_abuse", "poor_childhood_health",
                       "childhood_hunger", "domestic_violence", "childhood_migration")

obj2_outcomes <- tibble(
  outcome = c("cognitive_impairment", "functional_impairment", "kdm_advance", "phenoage_advance"),
  family  = c("logistic", "logistic", "linear", "linear")
)

obj2_exposures <- c(single_ace_items, "aces_score_cat", "aces_numeric")

obj2_results <- purrr::map_dfr(obj2_exposures, function(exp) {
  purrr::map2_dfr(obj2_outcomes$outcome, obj2_outcomes$family, function(out, fam) {
    run_four_models(df, exp, out, fam)
  })
})

obj3_exposure_map <- tribble(
  ~label,                              ~var,
  "KDM acceleration (continuous)",     "kdm_advance",
  "KDM acceleration (quartile)",       "kdm_res_quartile",
  "KDM accelerated aging (Y/N)",       "KDM_accelerated_aging",
  "PhenoAge acceleration (continuous)","phenoage_advance",
  "PhenoAge acceleration (quartile)",  "phenoage_res_quartile",
  "PhenoAge accelerated aging (Y/N)",  "Phenotypic_accelerated_aging"
)

obj3_outcomes <- c("cognitive_impairment", "functional_impairment")

obj3_results <- purrr::pmap_dfr(obj3_exposure_map, function(label, var) {
  purrr::map_dfr(obj3_outcomes, function(out) {
    run_four_models(df, var, out, family = "logistic") %>%
      mutate(exposure_label = label)
  })
})

saveRDS(obj2_results, file.path(path_tables, "obj2_results.rds"))
saveRDS(obj3_results, file.path(path_tables, "obj3_results.rds"))
write.csv(obj2_results, file.path(path_tables, "obj2_results.csv"), row.names = FALSE)
write.csv(obj3_results, file.path(path_tables, "obj3_results.csv"), row.names = FALSE)

obj2_results %>% filter(model == "Model 4") %>%
  select(exposure, outcome, term, estimate_exp, conf.low_exp, conf.high_exp, p.value)

obj3_results %>% filter(model == "Model 4") %>%
  select(exposure_label, outcome, term, estimate_exp, conf.low_exp, conf.high_exp, p.value)

