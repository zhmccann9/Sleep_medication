library(haven)
library(tidyverse)
library(readxl)
library(data.table)
library(dplyr)



sleep_questions <- read_excel("//cdc.gov/project/NCEZID_MECFS_Students/_Workspace/Zach/Projects/MECFSsleep/Data/Data for analysis/Sleep_MergedFile_20250717.xlsx")
sleep_medication <- read_excel("//cdc.gov/project/NCEZID_MECFS_Students/_Workspace/Zach/Projects/SleepMed/sleepmed tables and data/Sleep_Medications_20250731_v2.xlsx")


colnames(sleep_medication) <- tolower(colnames(sleep_medication))
colnames(sleep_questions) <- tolower(colnames(sleep_questions))
colnames(sleep_medication)[1] <- "final_id"


sleep_use <- sleep_medication %>%
  filter(use_sleep_medication == 1)
sleep_use %>%
  summarise(unique_ids = n_distinct(final_id))

cfs_count_summary <- sleep_use %>%
  filter(group == "CFS") %>%
  summarise(total_cfs_participants = n())


help_priority <- function(x) {
  vals <- na.omit(x)
  if (1 %in% vals) return(1)
  if (0 %in% vals) return(0)
  if (2 %in% vals) return(2)
  if (9 %in% vals) return(9)
  return(NA)
}

reason_priority <- function(x) {
  vals <- na.omit(x)
  if (1 %in% vals) return(1)
  if (length(vals) > 0) return(max(vals))
  return(NA)
}

reason_cols <- c(
  "reason_sleep", "reason_sleep_pain", "reason_sleep_mood",
  "reason_insomnia", "reason_insomnia_mood", "reason_insomnia_pain",
  "reason_rls_rlspain"
)

class_priority <- function(x) {
  vals <- na.omit(x)
  if (1 %in% vals) return(1)
  if (0 %in% vals) return(0)
  if (9 %in% vals) return(9)
  return(NA)
}

all_class_cols <- c(
  "bh_reccomended", "class_nbzra", "class_tricylic", "class_ssri", "class_antihistatime",
  "class_gaba", "class_musclerelaxer", "class_opioid", "class_benzo", "class_melatonin",
  "class_trazadone","class_cnsdepressant", "class_atypicalad", "class_other",
  "class_atypicalantipsych", "class_dopamineag",
  "class_supp"
)

class_cols <- c(
  "class_nbzra", "class_tricylic", "class_ssri", "class_antihistatime",
  "class_gaba", "class_musclerelaxer", "class_opioid", "class_benzo", "class_melatonin",
  "class_trazadone","class_cnsdepressant", "class_atypicalad", "class_other",
  "class_atypicalantipsych", "class_dopamineag"
)

# Group and summarize
# Combine rows by final_id
sleep_med <- sleep_medication %>%
  group_by(final_id) %>%
  summarise(
    # help_* with priority status
    help_sleep  = help_priority(help_sleep),
    help_cfs    = help_priority(help_cfs),
    help_either = help_priority(help_either),
    
    # use_sleep_medication with helpfulness priority
    use_sleep_medication = if (any(use_sleep_medication == 1, na.rm = TRUE)) {
      1
    } else {
      vals <- use_sleep_medication[!is.na(use_sleep_medication)]
      if (length(vals) > 0) max(vals) else NA
    },
    
    # reason column recode
    across(all_of(reason_cols), reason_priority),
    
    # class columns recode
    across(all_of(class_cols), class_priority),
    
    # Everything else: keep first value
    across(-c(help_sleep, help_cfs, help_either, use_sleep_medication, all_of(reason_cols)), ~ first(.x)),
    
    .groups = "drop"
  )

sleep_use <- sleep_med %>%
  filter(use_sleep_medication == 1)
sleep_use %>%
  summarise(unique_ids = n_distinct(final_id))

sleep_med %>%
  summarise(unique_ids = n_distinct(final_id))


getwd()

write.csv(sleep_med, "//cdc.gov/project/NCEZID_MECFS_Students/_Workspace/Zach/Projects/SleepMed/sleep_med_combined.csv", row.names = FALSE)


colnames(sleep_medication) <- tolower(colnames(sleep_medication))
colnames(sleep_questions) <- tolower(colnames(sleep_questions))

#combine data files
sleep_meds <- sleep_questions %>%
  left_join(sleep_med, by = "final_id", group)

sleep_use <- sleep_meds %>%
  filter(use_sleep_medication == 1)
sleep_use %>%
  summarise(unique_ids = n_distinct(final_id))

# Replace missing use_sleep_medication from merge with 0
#these are participants that use no medications
sleep_meds <- sleep_meds %>%
  mutate(across(c(use_sleep_medication), ~ replace_na(.x, 0)))  


sleep_meds <- sleep_meds %>%
  select(-"group")




sleep_meds <- sleep_meds %>%
  rename(group = `_group`)
sleep_meds <- sleep_meds %>%
  rename(onset = `_onset`)


me_sleepmed <- sleep_meds %>%
  filter(group != "HC")

library(gt)
library(gtable)
library(gtsummary)

missing_participants <- sleep_meds %>%
  filter(is.na(use_sleep_medication)) %>%
  select(final_id, group, all_of(class_cols))

##TABLE 1###
##recode values and create descriptive tables
# Step 1: Recode variables
sleep_meds_mod <- sleep_meds %>%
  mutate(
    ethnicity = case_when(
      ethnicity == 0 ~ "Hispanic",
      ethnicity == 1 ~ "Non hispanic",
      TRUE ~ as.character(ethnicity)
    ),
    sex = case_when(
      sex == 1 ~ "Male",
      sex == 2 ~ "Female",
      TRUE ~ as.character(sex)
    ),
    race_tri = case_when(
      race_tri == 1 ~ "White",
      race_tri == 2 ~ "Black",
      race_tri == 3 ~ "Other",
      TRUE ~ as.character(race_tri)
    ),
    marital = case_when(
      marital == 1 ~ "Married/committed",
      marital == 2 ~ "Previously married",
      marital == 3 ~ "Never married",
      TRUE ~ as.character(marital)
    ),
    education = case_when(
      education == 1 ~ "Less than HS",
      education == 2 ~ "HS",
      education == 3 ~ "College",
      education == 4 ~ "Post-college",
      TRUE ~ as.character(education)
    ),
    employment = case_when(
      employment == 1 ~ "Full-time",
      employment == 2 ~ "Part-time",
      employment == 3 ~ "Not Working",
      TRUE ~ as.character(employment)
    ),
    currentlyinsured = case_when(
      currentlyinsured == 1 ~ "Yes",
      currentlyinsured == 2 ~ "No",
      TRUE ~ as.character(currentlyinsured)
    ),
    use_sleep_medication = case_when(
      use_sleep_medication == 0 ~ "No",
      use_sleep_medication == 1 ~ "Yes",
      TRUE ~ as.character(use_sleep_medication)
    ),
  ) %>%
  mutate(
    onset_encoded = case_when(
      onset == "sudden" ~ 1,
      onset == "gradual" ~ 0,
      TRUE ~ NA_real_
    )
  ) %>%
  # Convert "Unknown" strings to NA for proper missing handling
  mutate(across(where(is.factor), as.character)) %>%
  mutate(across(where(is.character), ~ na_if(.x, "Unknown"))) %>%
  rename(
    Age = age,
    BMI = bmi,
    Ethnicity = ethnicity,
    Sex = sex,
    Race = race_tri,
    'Illness Duration (years)' = fatigue_duration_yrs,
    'Marital Status' = marital,
    'Education Level' = education,
    'Employment Status' = employment,
    'Insurance Status' = currentlyinsured,
    'Use Sleep Medication' = use_sleep_medication,
    Onset = onset,
    Onset_bi = onset_encoded
  )

me_sleepmed_mod <- sleep_meds_mod %>%
  filter(group != "HC")


# Recode NA as "Missing" for categorical variables
categorical_vars <- c("Sex", "Race", "Education Level", "Marital Status", 
                      "Ethnicity", "Employment Status", "Insurance Status", "Onset")

me_sleepmed_mod <- me_sleepmed_mod %>%
  mutate(across(all_of(categorical_vars), ~forcats::fct_explicit_na(.x, na_level = "Missing")))

# match labels to match to previous
me_sleepmed_mod <- me_sleepmed_mod %>%
  mutate(
    Race = forcats::fct_recode(Race,
                               "All others" = "Other",
                               "Black/African American" = "Black"
    ),
    Ethnicity = forcats::fct_recode(Ethnicity,
                                    "Non-Hispanic" = "Non hispanic"
    ),
    `Education Level` = forcats::fct_recode(`Education Level`,
                                            "Less than high school" = "Less than HS",
                                            "High school graduate" = "HS",
                                            "College graduate" = "College",
                                            "Post college" = "Post-college"
    ),
    `Employment Status` = forcats::fct_recode(`Employment Status`,
                                              "Not working" = "Not Working"
    ),
    `Insurance Status` = forcats::fct_recode(`Insurance Status`,
                                             "Insured" = "Yes",
                                             "Uninsured"  = "No"
    ),
    Onset = forcats::fct_recode(Onset,
                                "Gradual" = "gradual",
                                "Sudden"  = "sudden"
    )
  ) %>%
  
  # order vars
  mutate(
    Sex = forcats::fct_relevel(Sex, "Female", "Male", "Missing"),
    Race = forcats::fct_relevel(Race, "White", "Black/African American", "All others", "Missing"),
    Ethnicity = forcats::fct_relevel(Ethnicity, "Non-Hispanic", "Hispanic", "Missing"),
    "Marital Status" = forcats::fct_relevel(`Marital Status`,
                                            "Married/committed", "Previously married", "Never married", "Missing"),
    `Employment Status` = forcats::fct_relevel(`Employment Status`,
                                               "Full-time", "Part-time", "Not working", "Missing"),
    `Education Level` = forcats::fct_relevel(`Education Level`,
                                             "Less than high school", "High school graduate",
                                             "College graduate", "Post college", "Missing"),
    `Insurance Status` = forcats::fct_relevel(`Insurance Status`, "Insured", "Uninsured", "Missing"),
    Onset = forcats::fct_relevel(Onset, "Gradual", "Sudden", "Missing")
  )


# Build out table
sumtable <- me_sleepmed_mod %>%
  select(
    'Use Sleep Medication', Age, Sex, Race, Ethnicity,
    'Marital Status', 'Employment Status',
    'Insurance Status', 'Education Level',
    BMI, 'Illness Duration (years)', Onset
  ) %>%
  tbl_summary(
    by = 'Use Sleep Medication',
    missing = "no",
    percent = "column",
    type = list(all_continuous() ~ "continuous2", all_categorical() ~ "categorical"),
    digits = list(all_continuous() ~ 2, all_categorical() ~ list(n = 0, p = 2)),
    statistic = list(all_continuous() ~ "{mean} ({sd})", all_categorical() ~ "{n} ({p}%)")
  ) %>%
  add_overall() %>%                           # overall column (not used in tests)
  add_p(                                      # p-values compare Not taking vs Taking only
    pvalue_fun = ~style_pvalue(.x, digits = 2)
    # Optional: lock in specific tests
    # , test = list(all_continuous() ~ "t.test", all_categorical() ~ "chisq.test")
  ) %>%
  modify_header(
    label ~ "**Variable**",
    stat_0 ~ "**Overall (n = {n})**",
    stat_1 ~ "**Not taking (n = {n})**",
    stat_2 ~ "**Taking (n = {n})**",
    p.value ~ "**P-value**"
  ) %>%
  # header
  modify_spanning_header(c("stat_1", "stat_2") ~ "**Sleep medication Status**")


# labels for missing values
sumtable$table_body <- sumtable$table_body %>%
  mutate(label = ifelse(is.na(label), "", label))

# Reorder vara
sumtable$table_body <- sumtable$table_body %>%
  arrange(match(variable, c("Age", "Sex", "Race", "Ethnicity", 
                            "Marital Status", "Employment Status", 
                            "Insurance Status", "Education Level", 
                            "BMI", "Illness Duration (years)", "Onset")))




###HELPFUL VS NOT HELPFUL TABLE. TABLE 2 ITEM 3####

# Filter
sleep_med_filtered <- sleep_medication %>%
  filter(use_sleep_medication == 1, group == "CFS")

# Recode help status
sleep_med_filtered <- sleep_med_filtered %>%
  mutate(help_either = case_when(
    help_sleep == 9 & help_cfs == 9 ~ 9,           # both missing
    help_sleep == 9 ~ help_cfs,                    # sleep missing, use cfs
    help_cfs == 9 ~ help_sleep,                    # cfs missing, use sleep
    help_sleep == 1 | help_cfs == 1 ~ 1,           # either helpful
    help_sleep == 2 | help_cfs == 2 ~ 2,           # either maybe
    help_sleep == 0 & help_cfs == 0 ~ 0,           # both not helpful
    TRUE ~ NA_real_                                # fallback
  ))

# Update for old version of form
#8 = use old version
sleep_med_filtered <- sleep_med_filtered %>%
  mutate(help_sleep = case_when(
    usedoldversionofform == 1 & help_sleep == 9 ~ 8,
    TRUE ~ help_sleep  # keep original value otherwise
  ))

# Summary table function with dynamic total
create_help_summary <- function(df, var_name, total_n) {
  df %>%
    filter(!is.na(.data[[var_name]]), .data[[var_name]] %in% c(0, 1, 2, 8, 9)) %>%
    count(!!sym(var_name)) %>%
    mutate(
      Response = recode(as.character(!!sym(var_name)),
                        "0" = "Not Helpful", "1" = "Helpful",
                        "2" = "May Help", "8" = "Not Available", "9" = "Missing"), #now featuring 8!
      Count = n,
      Percent = round(100 * Count / total_n, 2),
      Label = paste0(Count, " (", Percent, "%)")
    ) %>%
    select(Response, Label)
}

#total helpful rows
total_n <- nrow(sleep_med_filtered)

help_sleep  <- create_help_summary(sleep_med_filtered, "help_sleep", total_n) %>% rename(`Underlying Condition` = Label)
help_cfs    <- create_help_summary(sleep_med_filtered, "help_cfs", total_n) %>% rename(`ME/CFS` = Label)
help_either <- create_help_summary(sleep_med_filtered, "help_either", total_n) %>% rename(`Underlying Condition or ME/CFS` = Label)

# Combine summaries
combined_help_summary <- full_join(help_sleep, help_cfs, by = "Response") %>%
  full_join(help_either, by = "Response") %>%
  replace_na(list(
    `Sleep Symptoms` = "0 (0%)",
    `ME/CFS Symptoms` = "0 (0%)",
    `Sleep or ME/CFS` = "0 (0%)"
  )) %>%
  mutate(Response = factor(Response, levels = c("Helpful", "Not Helpful", "May Help", "Counted as 8", "Missing"))) %>%
  arrange(Response) %>%
  bind_rows(
    tibble(
      Response = "Total",
      `Underlying Condition` = paste0(total_n, " (100%)"),
      `ME/CFS` = paste0(total_n, " (100%)"),
      `Underlying Condition or ME/CFS` = paste0(total_n, " (100%)")
    )
  )

combined_help_summary

##export to word
library(officer)
library(flextable)

# Convert tibble to flextable
ft <- flextable(combined_help_summary)



####REASON BART CHART####
##Supplement###
reason_priority <- function(x) {
  vals <- na.omit(x)
  if (1 %in% vals) return(1)
  if (length(vals) > 0) return(max(vals))
  return(NA)
}

reason_cols <- c(
  "reason_sleep", "reason_sleep_pain", "reason_sleep_mood",
  "reason_insomnia", "reason_insomnia_mood", "reason_insomnia_pain",
  "reason_rls_rlspain"
)


##CFS only
cfs_reason_summary <- sleep_use %>%
  filter(group == "CFS") %>%
  pivot_longer(cols = all_of(reason_cols), names_to = "reason", values_to = "use") %>%
  group_by(reason) %>%
  summarise(count = sum(use == 1, na.rm = TRUE), .groups = 'drop') %>%
  arrange(desc(count)) %>%
  left_join(sleep_medication %>%
              filter(group == "CFS") %>%
              summarise(total = n_distinct(final_id)), by = character()) %>%
  mutate(percentage = (count / total) * 100)


cfs_reason_summary <- cfs_reason_summary %>%
  mutate(reason = recode(reason,
                         reason_sleep = "Sleep",
                         reason_insomnia = "Insomnia",
                         reason_sleep_pain = "Sleep+Pain",
                         reason_rls_rlspain = "Restless Leg Syndrome",
                         reason_sleep_mood = "Sleep+Mood",
                         reason_insomnia_mood = "Insomnia+Mood",
                         reason_insomnia_pain = "Insomnia+Pain"))


ggplot(cfs_reason_summary, aes(x = reorder(reason, -count), y = count)) +
  geom_bar(stat = "identity", fill = "#4F81BD") +
  labs(title = "Reasons for Using Sleep Medications Among CFS Participants",
       x = "Reason",
       y = "Number of Participants",
       caption = "Note: n = 262 patients/391 Prescriptions") +
  theme_minimal() +
  geom_text(aes(label = ifelse(count > 0, paste0(count, " (", round(percentage, 2), "%)"), "")), 
          vjust = -0.5, color = "black") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))












##set up ttests/other figs
test_vars<-c("mfi_gf",
             "mfi_pf",
             "mfi_ra",
             "mfi_rm",
             "mfi_mf",
             "promis_f_t",
             "promis_sd_t",
             "promis_sri_t",
             "promis_pi_t",
             "promis_pb_t",
             "sym10_score",
             "sym11_score",
             "physhlth",
             "menthlth",
             "sf36_pcs_t",
             "sf36_mcs_t",
             "sf36_pf_t",
             "sf36_rp_t",
             "sf36_bp_t",
             "sf36_gh_t",
             "sf36_re_t",
             "sf36_sf_t",
             "sf36_mh_t",
             "sf36_vt_t"
)

var_labels <- tibble(
  Variable = c(
    "mfi_gf", "mfi_pf", "mfi_ra", "mfi_rm", "mfi_mf", "promis_f_t", "promis_sd_t", "promis_sri_t",
    "promis_pi_t", "promis_pb_t", "sym10_score", "sym11_score", "physhlth", "menthlth", "sf36_pcs_t",
    "sf36_mcs_t", "sf36_pf_t", "sf36_rp_t", "sf36_bp_t", "sf36_gh_t", "sf36_re_t", "sf36_sf_t",
    "sf36_mh_t", "sf36_vt_t"
  ),
  Label = c(
    "General Fatigue", "Physical Fatigue", "Reduced Activity", "Reduced Motivation", "Mental Fatigue",
    "Fatigue ", "Sleep Disturbance ", "Sleep-Related Impairment ",
    "Pain Interference ", "Pain Behavior ",
    "Symptom 10 (Unrefreshing Sleep)", "Symptom 11 (Sleep Problems)", 
    "Physical Health Days", "Mental Health Days",
    "Physical Component Summary ", "Mental Component Summary ",
    "Physical Functioning ", "Role Physical ", "Bodily Pain ",
    "General Health ", "Role Emotional ", "Social Functioning",
    "Mental Health ", "Vitality "
  )
)




library(dplyr)
library(tidyr)
library(janitor)

# function to calculate summary statistics
calc_summary_stats <- function(df, group_name) {
  df %>%
    select(all_of(test_vars)) %>%
    pivot_longer(cols = everything(), names_to = "Variable", values_to = "Value") %>%
    group_by(Variable) %>%
    summarise(
      Group = group_name,
      N = sum(!is.na(Value)),
      Mean = round(mean(Value, na.rm = TRUE), 2),
      Std_Dev = round(sd(Value, na.rm = TRUE), 2),
      Std_Error = round(sd(Value, na.rm = TRUE) / sqrt(sum(!is.na(Value))), 2),
      Minimum = round(min(Value, na.rm = TRUE), 2),
      Lower_Quartile = round(quantile(Value, 0.25, na.rm = TRUE), 2),
      Median = round(median(Value, na.rm = TRUE), 2),
      Upper_Quartile = round(quantile(Value, 0.75, na.rm = TRUE), 2),
      Maximum = round(max(Value, na.rm = TRUE), 2),
      CI_Lower = round(mean(Value, na.rm = TRUE) - qt(0.975, df = N - 1) * (Std_Error), 2),  # 95% CI Lower Bound
      CI_Upper = round(mean(Value, na.rm = TRUE) + qt(0.975, df = N - 1) * (Std_Error), 2),  # 95% CI Upper Bound
      .groups = "drop"
    )
}

library(openxlsx)
library(dplyr)

prefix_summary <- function(df, prefix) {
  df %>%
    rename_with(~ paste0(prefix, "_", .), -Variable)
}

#Compute summaries
overall_summary <- calc_summary_stats(me_sleepmed, "Overall") %>% prefix_summary("Overall")
yes_summary     <- calc_summary_stats(filter(me_sleepmed, use_sleep_medication == "1"), "Use") %>% prefix_summary("Use")
no_summary      <- calc_summary_stats(filter(me_sleepmed, use_sleep_medication == "0"), "No Use") %>% prefix_summary("NoUse")

#Join on Variable
summary_combined <- reduce(list(overall_summary, yes_summary, no_summary), full_join, by = "Variable")

# Order columns and prepare for Excel formatting
# Extract and sort column groups
overall_cols <- grep("^Overall_", names(summary_combined), value = TRUE)
use_cols     <- grep("^Use_", names(summary_combined), value = TRUE)
nouse_cols   <- grep("^NoUse_", names(summary_combined), value = TRUE)

summary_ordered <- summary_combined %>%
  select(Variable, all_of(overall_cols), all_of(use_cols), all_of(nouse_cols))

# Replace varnames with labels
summary_ordered <- summary_ordered %>%
  left_join(var_labels, by = "Variable") %>%
  relocate(Label, .before = Variable) %>%
  rename(Description = Label)


# Create workbook
wb <- createWorkbook()
addWorksheet(wb, "Summary")

# Write data (row 2 = row 1 header)
writeData(wb, "Summary", summary_ordered, startRow = 2, headerStyle = createStyle(textDecoration = "bold"))

# merge header cells
n_stats <- length(overall_cols)  # should be 8 if standard
mergeCells(wb, "Summary", cols = 2:(1 + n_stats), rows = 1)
mergeCells(wb, "Summary", cols = (2 + n_stats):(1 + 2 * n_stats), rows = 1)
mergeCells(wb, "Summary", cols = (2 + 2 * n_stats):(1 + 3 * n_stats), rows = 1)

# Header names
writeData(wb, "Summary", x = "Overall", startCol = 2, startRow = 1)
writeData(wb, "Summary", x = "Use",     startCol = 2 + n_stats, startRow = 1)
writeData(wb, "Summary", x = "No Use",  startCol = 2 + 2 * n_stats, startRow = 1)

# Stylin' on dem junts
header_style <- createStyle(halign = "center", textDecoration = "bold")
addStyle(wb, "Summary", style = header_style, rows = 1, cols = 2:(1 + 3 * n_stats), gridExpand = TRUE)

# Save
saveWorkbook(wb, "summary_table_outcomes_sleepmed_grouped.xlsx", overwrite = TRUE)




# actual sumstats
ttest_summary <- lapply(test_vars, function(var) {
  df <- me_sleepmed %>%
    filter(use_sleep_medication %in% c(0, 1)) %>%
    select(use_sleep_medication, !!sym(var)) %>%
    rename(group = use_sleep_medication, value = !!sym(var)) %>%
    filter(!is.na(value))
  
  if (n_distinct(df$group) < 2) {
    return(tibble(
      Variable = var,
      Mean_Use = NA_real_,
      Mean_NoUse = NA_real_,
      Mean_Diff = NA_real_,
      Mean_Diff_Abs = NA_real_,
      P_Value = NA_real_
    ))
  }
  
  # Compute means
  mean_use <- mean(df$value[df$group == 1], na.rm = TRUE)
  mean_nouse <- mean(df$value[df$group == 0], na.rm = TRUE)
  diff <- mean_use - mean_nouse
  
  # Run t-test
  test <- t.test(value ~ group, data = df)
  pval <- test$p.value
  
  tibble(
    Variable = var,
    Mean_Use = round(mean_use, 2),
    Mean_NoUse = round(mean_nouse, 2),
    Mean_Diff = round(diff, 2),
    Mean_Diff_Abs = round(abs(diff), 2),
    P_Value = signif(pval, 3)
  )
}) %>%
  bind_rows()

# Add variable descriptions
ttest_summary <- ttest_summary %>%
  left_join(var_labels, by = "Variable") %>%
  relocate(Label, .before = Variable) %>%
  rename(Description = Label)

# Export to xls
library(writexl)
write_xlsx(ttest_summary, "mean_difference_ttests.xlsx")


suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(ggplot2)
  library(stringr); library(tibble); library(scales)
})


##Convert y/n to 1/0
me_sleepmed <- me_sleepmed %>%
  mutate(
    use_sleep_medication = case_when(
      use_sleep_medication %in% c(1,"1",TRUE,"Yes","yes") ~ 1L,
      use_sleep_medication %in% c(0,"0",FALSE,"No","no")  ~ 0L,
      TRUE ~ NA_integer_
    ),
    SleepMedUse = factor(
      ifelse(use_sleep_medication == 1, "Taking",
             ifelse(use_sleep_medication == 0, "Not Taking", NA)),
      levels = c("Taking","Not Taking")
    )
  )

##Order domains
present_vars <- intersect(test_vars, names(me_sleepmed))

# fallback labels if var_labels is missing or incomplete
if (!exists("var_labels") || !all(c("Variable","Label") %in% names(var_labels))) {
  var_labels <- tibble(Variable = present_vars, Label = present_vars)
} else {
  var_labels <- var_labels %>%
    bind_rows(tibble(
      Variable = setdiff(present_vars, var_labels$Variable),
      Label    = setdiff(present_vars, var_labels$Variable)
    )) %>% distinct(Variable, .keep_all = TRUE)
}

domain_lookup <- tibble(Variable = present_vars) %>%
  mutate(
    Domain = case_when(
      str_detect(Variable,"^sf36_")   ~ "SF-36",
      str_detect(Variable,"^mfi_")    ~ "MFI-20",
      str_detect(Variable,"^promis_") ~ "PROMIS",
      str_detect(Variable,"^sym\\d+") ~ "CDC-SI",
      str_detect(Variable,"hlth")     ~ "Health Days",
      TRUE                            ~ "Other"
    ),
    Domain = factor(Domain, levels = c("SF-36","MFI-20","PROMIS","CDC-SI","Health Days","Other"))
  )

##make use data long
long_data <- me_sleepmed %>%
  select(SleepMedUse, any_of(present_vars)) %>%
  filter(SleepMedUse %in% c("Taking","Not Taking")) %>%
  pivot_longer(-SleepMedUse, names_to = "Variable", values_to = "Value") %>%
  filter(!is.na(Value))


#sumstats by group
sumstats <- long_data %>%
  group_by(Variable, SleepMedUse) %>%
  summarise(N = dplyr::n(), Mean = mean(Value), SD = sd(Value), .groups = "drop") %>%
  mutate(
    SE = SD / sqrt(pmax(N,1)),
    t_crit = ifelse(N > 1, qt(0.975, df = pmax(N - 1, 1)), NA_real_),
    CI_Lower = Mean - t_crit * SE,
    CI_Upper = Mean + t_crit * SE
  )

#calculate p values
pvals <- long_data %>%
  group_by(Variable) %>%
  summarise(
    n_taking = sum(SleepMedUse == "Taking"),
    n_not    = sum(SleepMedUse == "Not Taking"),
    p_value  = if (min(n_taking, n_not) >= 2)
      tryCatch(t.test(Value ~ SleepMedUse)$p.value, error = function(e) NA_real_)
    else NA_real_,
    .groups = "drop"
  ) %>%
  mutate(
    sig_star = case_when(
      !is.na(p_value) & p_value <= 0.001 ~ "***",
      !is.na(p_value) & p_value <  0.01  ~ "**",
      !is.na(p_value) & p_value <  0.05  ~ "*",
      TRUE                               ~ ""
    )
  )

#merge labels and domains
meta <- sumstats %>%
  left_join(var_labels,  by = "Variable") %>%
  mutate(Description = if_else(is.na(Label) | Label == "", Variable, Label)) %>%
  left_join(domain_lookup, by = "Variable")


#order vars (highest score by taking group)
order_df <- meta %>%
  filter(SleepMedUse == "Taking") %>%
  mutate(TakingMean = Mean) %>%
  arrange(Domain, desc(replace_na(TakingMean, -Inf)), Description) %>%
  select(Variable, Domain, Description) %>%
  mutate(idx = row_number())  # global y-order


#offset branches (are they called branches? trees/)
plot_data <- meta %>%
  left_join(pvals, by = "Variable") %>%
  left_join(order_df, by = c("Variable","Domain","Description")) %>%
  mutate(y_pos = idx + ifelse(SleepMedUse == "Taking", +0.22, -0.22))

#make sure scale is in the right order
plot_data <- plot_data %>%
  mutate(
    SleepMedUse = str_trim(as.character(SleepMedUse)),
    SleepMedUse = ifelse(SleepMedUse %in% c("Taking","Not Taking"), SleepMedUse, NA_character_)
  ) %>%
  filter(!is.na(SleepMedUse)) %>%
  mutate(SleepMedUse = factor(SleepMedUse, levels = c("Taking","Not Taking")))
present_lvls <- levels(plot_data$SleepMedUse)
col_vals <- c("Taking" = "#4F81BD", "Not Taking" = "gray70")[present_lvls]
shp_vals <- c("Taking" = 16,        "Not Taking" = 15)[present_lvls]


##make sure the domains are within the graph area
domain_bounds <- order_df %>%
  group_by(Domain) %>%
  summarise(min_idx = min(idx), max_idx = max(idx), .groups = "drop") %>%
  arrange(Domain)
sep_y <- if (nrow(domain_bounds) > 1) head(domain_bounds$max_idx, -1) + 0.5 else numeric(0)
domain_centers <- domain_bounds %>% mutate(y_center = (min_idx + max_idx) / 2)

# x axis safety
x_max <- suppressWarnings(max(plot_data$CI_Upper, plot_data$Mean, na.rm = TRUE))
if (!is.finite(x_max)) x_max <- suppressWarnings(max(long_data$Value, na.rm = TRUE))
if (!is.finite(x_max) || x_max <= 0) x_max <- 1

# domain labels on right
right_gap <- 0.05 * (x_max - 0)
heads_df <- domain_centers %>%
  transmute(Domain, y = y_center, x_label = x_max + right_gap)

# grid breaks
major_by <- 20; minor_by <- 5
major_breaks <- seq(0, ceiling(x_max/major_by)*major_by, by = major_by)
minor_breaks <- seq(0, ceiling(x_max/minor_by)*minor_by, by = minor_by)

# add stars to relevant vars
y_labels <- order_df %>%
  left_join(select(pvals, Variable, sig_star), by = "Variable") %>%
  mutate(sig_star = replace_na(sig_star, ""),
         label_star = if_else(sig_star == "", Description, paste0(Description, " ", sig_star))) %>%
  arrange(idx) %>%
  pull(label_star)


#actually plot the thing
p <- ggplot(plot_data, aes(x = Mean, y = y_pos, color = SleepMedUse, shape = SleepMedUse)) +
  geom_hline(yintercept = sep_y, color = "black") +
  geom_pointrange(aes(xmin = CI_Lower, xmax = CI_Upper), linewidth = 0.4) +
  geom_text(data = heads_df,
            aes(x = x_label, y = y, label = Domain),
            inherit.aes = FALSE, hjust = 0, vjust = 0.5, fontface = "bold", size = 4) +
  coord_cartesian(
    xlim = c(0, max(heads_df$x_label) + 0.02 * (x_max - 0)),
    clip = "off"
  ) +
  scale_color_manual(
    name   = "Sleep Med Status",
    values = col_vals,
    breaks = present_lvls,
    drop   = FALSE
  ) +
  scale_shape_manual(
    name   = "Sleep Med Status",
    values = shp_vals,
    breaks = present_lvls,
    drop   = FALSE
  ) +
  scale_y_continuous(
    breaks = order_df$idx,
    labels = y_labels,
    expand = expansion(add = 0.6)
  ) +
  scale_x_continuous(
    breaks = major_breaks,
    minor_breaks = minor_breaks,
    expand = expansion(mult = c(0, 0.02))
  ) +
  labs(
    title = "Group Means by Outcome • Taking vs Not Taking Sleep Medication",
    x = "Mean", y = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    legend.position = "right",
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    panel.grid.major.x = element_line(color = "grey60", linewidth = 0.45),  # 20s
    panel.grid.minor.x = element_line(color = "grey88", linewidth = 0.35),  # 5s
    plot.margin = margin(t = 10, r = 30, b = 10, l = 12)
  )

print(p)



# Save
# ggsave("forest_all_variables_by_domain.png", forest_all, width = 10, height = 14, dpi = 300)



library(dplyr)
library(tidyr)
library(ggplot2)

# TOP 6 MOST USEFUL MEDICATIONS
#technically I only need a few of the class columns, but it doesn't hurt to have them all
topN <- 6
class_cols <- c(
  "class_nbzra","class_tricylic","class_ssri","class_antihistatime",
  "class_gaba","class_musclerelaxer","class_opioid","class_benzo",
  "class_melatonin","class_trazadone","class_cnsdepressant",
  "class_atypicalad","class_other","class_atypicalantipsych","class_dopamineag"
)

# Helpeither table (same rules as earlier)
# 0 = Not Helpful, 1 = Helpful, 2 = Maybe Helpful, 9 = Missing
sm <- sleep_medication %>%
  filter(group == "CFS") %>%
  mutate(
    use_sleep_medication = as.numeric(as.character(use_sleep_medication)),
    help_sleep           = as.numeric(as.character(help_sleep)),
    help_cfs             = as.numeric(as.character(help_cfs)),
    help_either = case_when(
      help_sleep == 1 | help_cfs == 1 ~ 1,
      help_sleep == 2 | help_cfs == 2 ~ 2,
      help_sleep == 0 | help_cfs == 0 ~ 0,
      help_sleep == 9 & help_cfs == 9 ~ 9,
      TRUE ~ 9
    )
  )

#longify data, create labels
presc_long <- sm %>%
  filter(use_sleep_medication == 1) %>%
  select(all_of(class_cols), help_either) %>%
  pivot_longer(all_of(class_cols), names_to = "Medication_Class", values_to = "Used") %>%
  mutate(Used = as.numeric(as.character(Used))) %>%
  filter(Used == 1) %>%
  mutate(
    ClassLabel = recode(Medication_Class,
                        class_nbzra             = "Non-BZA receptor agonists",
                        class_benzo             = "Benzodiazepine",
                        class_melatonin         = "Melatonin receptor agonist",
                        class_trazadone         = "Trazodone",
                        class_tricylic          = "Tricyclic antidepressant",
                        class_gaba              = "GABA analogue",
                        class_musclerelaxer     = "Muscle relaxer",
                        class_antihistatime     = "Antihistamine",
                        class_dopamineag        = "Dopamine agonist",
                        class_atypicalantipsych = "Atypical antipsychotic",
                        class_other             = "Other",
                        class_cnsdepressant     = "CNS depressant",
                        class_opioid            = "Opioid",
                        class_ssri              = "SSRI",
                        class_atypicalad        = "Atypical antidepressant"
    ),
    Response = case_when(
      help_either == 1 ~ "Helpful",
      help_either == 2 ~ "Maybe Helpful",
      help_either == 0 ~ "Not Helpful",
      help_either %in% c(8, 9) ~ "Missing"
    )
  )

#pull top classes
top_labels <- presc_long %>%
  count(ClassLabel, name = "Total_Used") %>%
  arrange(desc(Total_Used)) %>%
  pull(ClassLabel) %>%
  head(topN)

#counts+%s
plot_df <- presc_long %>%
  filter(ClassLabel %in% top_labels) %>%
  count(ClassLabel, Response, name = "n") %>%
  group_by(ClassLabel) %>%
  mutate(
    Total   = sum(n),
    Pct     = 100 * n / pmax(Total, 1),        # unrounded height
    Percent = round(Pct, 1),                   # pretty label
    Label   = paste0(n, " (", Percent, "%)")
  ) %>%
  ungroup()

# order classes by Helpful %
class_order <- plot_df %>%
  filter(Response == "Helpful") %>%
  arrange(desc(Percent)) %>%
  pull(ClassLabel) %>% unique()

plot_df <- plot_df %>%
  mutate(ClassLabel = factor(ClassLabel, levels = class_order))


##stack all bars other than helpful
idx_tbl <- tibble(ClassLabel = levels(plot_df$ClassLabel)) %>%
  mutate(idx = seq_along(ClassLabel))

dodge <- -0.20
bar_w <- 0.40

df_left <- plot_df %>%
  filter(Response == "Helpful") %>%
  left_join(idx_tbl, by = "ClassLabel") %>%
  mutate(x = idx + dodge)

df_right <- plot_df %>%
  filter(Response %in% c("Maybe Helpful","Not Helpful","Missing")) %>%
  left_join(idx_tbl, by = "ClassLabel") %>%
  mutate(
    x = idx - dodge,
    Response    = factor(Response, levels = c("Maybe Helpful","Not Helpful","Missing")),
    stack_order = as.integer(Response)         # bottom->top = Maybe, Not, Missing
  )

#Put labels in the middle
df_right_labels <- df_right %>%
  arrange(ClassLabel, x, Response) %>%
  group_by(ClassLabel, x) %>%
  mutate(
    ymax = cumsum(Pct),
    ymin = ymax - Pct,
    y    = (ymin + ymax) / 2
  ) %>%
  ungroup()

df_left_labels <- df_left %>%
  mutate(y = Pct / 2)


# --- colors ---
fill_colors <- c(
  "Helpful"       = "#1b5ea6",  # slightly darker blue for readability
  "Maybe Helpful" = "#aec7e8",
  "Not Helpful"   = "azure2",
  "Missing"       = "grey80"
)

label_size <- 2.6  # shrink labels to fit

ggplot() +
  # right stacked bars
  geom_col(
    data = df_right,
    aes(x = x, y = Pct, fill = Response, order = stack_order),
    width = bar_w
  ) +
  # left helpful bar
  geom_col(
    data = df_left,
    aes(x = x, y = Pct, fill = "Helpful"),
    width = bar_w
  ) +
  # right labels
  geom_text(
    data = df_right,
    aes(x = x, y = Pct, label = Label, group = Response, order = stack_order),
    position = position_stack(vjust = 0.5),
    inherit.aes = FALSE,
    size = label_size,
    color = "black",
    check_overlap = TRUE
  ) +
  #left labes
  geom_text(
    data = df_left,
    aes(x = x, y = Pct / 2, label = Label),
    inherit.aes = FALSE,
    size = label_size,
    color = "black",
    fontface = "bold",
    check_overlap = TRUE
  ) +
  scale_x_continuous(breaks = idx_tbl$idx, labels = as.character(idx_tbl$ClassLabel)) +
  scale_fill_manual(
    values = fill_colors,
    breaks = c("Helpful","Maybe Helpful","Not Helpful","Missing"),
    name   = "Response"
  ) +
  labs(
    title = "Helpfulness of Top Medication Classes (CFS only, by prescriptions)",
    x = "Medication Class", y = "Percent of Prescriptions"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.major.x = element_blank()
  )



