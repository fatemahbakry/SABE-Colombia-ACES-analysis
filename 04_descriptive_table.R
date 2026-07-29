# ===== 04_descriptive_table.R =====
# Descriptive Table 1, overall and stratified by sex

library(dplyr)
library(gtsummary)
library(flextable)

path_base   <- "C:/Users/fatma/Desktop"
path_tables <- "D:/OneDrive/Desktop/SABE_Analysis/outputs"

df <- readRDS(file.path(path_base, "tabla1_data_analysis_dataset.rds"))

table1_by_sex <- df %>%
  select(age, ethnicity, residence_area, education_grouped, adult_sep,
         low_childhood_sep, emotional_abuse, poor_childhood_health,
         childhood_hunger, domestic_violence, childhood_migration, aces_score,
         smoking_status, alcohol_use_binary, physical_inactivity, bmi_category,
         cognitive_impairment, functional_impairment,
         KDM_accelerated_aging, Phenotypic_accelerated_aging,
         kdm_advance, phenoage_advance,
         sex) %>%
  tbl_summary(
    by = sex,
    statistic = list(all_continuous() ~ "{mean} ({sd})",
                     all_categorical() ~ "{n} ({p}%)"),
    digits = all_continuous() ~ 1
  ) %>%
  add_overall() %>%
  add_p() %>%
  bold_labels() %>%
  modify_header(label ~ "**Characteristic**")

table1_by_sex

# Save to Word
table1_by_sex %>%
  as_flex_table() %>%
  flextable::save_as_docx(path = file.path(path_tables, "Table1_by_sex.docx"))

cat("Sex-stratified descriptive table saved.\n")