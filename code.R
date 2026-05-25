### Read the file
library(readxl)

desktop_path <- file.path(Sys.getenv("USERPROFILE"), "Desktop", "QRA_saved.xlsx")
QRA_saved <- read_excel(desktop_path)

### Perform classification processing on age and BMI.
library(dplyr)

QRA_saved <- QRA_saved %>%
  mutate(
    age_group = case_when(
      age >= 40 & age <= 49 ~ "40-49",
      age >= 50 & age <= 59 ~ "50-59",
      age >= 60 & age <= 69 ~ "60-69",
      age >= 70 & age <= 74 ~ "70-74",
      TRUE ~ NA_character_
    ),
    BMI_group = case_when(
      BMI >= 18.5 ~ ">=18.5",
      BMI < 18.5  ~ "<18.5",
      TRUE ~ NA_character_
    )
  )

### Organize the outcome variables，generating "outcome_1" and "GC_binary"
QRA_saved <- QRA_saved %>%
  mutate(
    outcome_1 = case_when(
      outcome %in% c("GC", "non-epithelial tumor") ~ "GC",
      outcome %in% c("HGIN", "LGIN")               ~ "GPL",
      outcome %in% c("inflammation", "normal")      ~ "inflammation/normal",
      TRUE ~ NA_character_
    ),
    GC_binary = case_when(
      outcome_1 == "GC" ~ 1,
      !is.na(outcome_1)  ~ 0,
      TRUE ~ NA_real_
    )
  )

### Training set(2022) and validation set(2023+2024) split
# Split two sets based on participate_year
train_QRA <- QRA_saved[QRA_saved$participate_year == 2022, ]
val_QRA   <- QRA_saved[QRA_saved$participate_year %in% c(2023, 2024), ]

table(QRA_saved$participate_year)  
nrow(train_QRA)  
nrow(val_QRA)    

### Baseline Characteristics of all Participants: 144,329
### table 1
library(gtsummary)
table1 <- QRA_saved %>%
  dplyr::select(age_group, sex, education, BMI_group, smoking_status, drinking_status,
                pickled_food, vegetable, fruit, hot_food_tea,
                history_of_gastroscopy, history_of_peptic_ulcer,
                upper_gastrointestinal_symptoms,
                Family_history_of_GC_in_first_degree_relatives,
                HP_infection) %>%
  tbl_summary(
    digits = list(all_categorical() ~ c(0, 2)),
    type = everything() ~ "categorical",
    statistic = everything() ~ "{n} ({p}%)"
  )

table2 <- QRA_saved %>%
  dplyr::select(age_group, sex, education, BMI_group, smoking_status, drinking_status,
                pickled_food, vegetable, fruit, hot_food_tea,
                history_of_gastroscopy, history_of_peptic_ulcer,
                upper_gastrointestinal_symptoms,
                Family_history_of_GC_in_first_degree_relatives,
                HP_infection,
                GC_binary) %>%
  tbl_summary(
    by = GC_binary,
    digits = list(all_categorical() ~ c(0, 2)),
    type = everything() ~ "categorical",
    statistic = everything() ~ "{n} ({p}%)"
  ) %>%
  add_p(test = everything() ~ chisq.test) %>%
  modify_header(statistic ~ "**chisq Statistic**") %>%
  modify_table_body(
    ~.x %>%
      mutate(
        statistic = round(as.numeric(statistic), 2)
      )
  )

merged_tables1 <- tbl_merge(
  list(table1, table2),
  tab_spanner = c("All", "GC/Non-GC")
)

library(officer)
library(flextable)

save_path <- file.path(Sys.getenv("USERPROFILE"), "Desktop",
                       "Baseline Characteristics of the Participants.docx")

ft <- as_flex_table(merged_tables1)

doc <- read_docx() %>%
  body_add_flextable(ft)

print(doc, target = save_path)

### Baseline Characteristics of the Participants from Training Set (2022)
### table S3
library(dplyr)
library(gtsummary)
library(officer)
library(flextable)

table1_train <- train_QRA %>%
  dplyr::select(age_group, sex, education, BMI_group, smoking_status, drinking_status,
                pickled_food, vegetable, fruit, hot_food_tea,
                history_of_gastroscopy, history_of_peptic_ulcer,
                upper_gastrointestinal_symptoms,
                Family_history_of_GC_in_first_degree_relatives,
                HP_infection) %>%
  tbl_summary(
    digits = list(all_categorical() ~ c(0, 2)),
    type = everything() ~ "categorical",
    statistic = everything() ~ "{n} ({p}%)"
  )

table2_train <- train_QRA %>%
  dplyr::select(age_group, sex, education, BMI_group, smoking_status, drinking_status,
                pickled_food, vegetable, fruit, hot_food_tea,
                history_of_gastroscopy, history_of_peptic_ulcer,
                upper_gastrointestinal_symptoms,
                Family_history_of_GC_in_first_degree_relatives,
                HP_infection,
                GC_binary) %>%
  tbl_summary(
    by = GC_binary,
    digits = list(all_categorical() ~ c(0, 2)),
    type = everything() ~ "categorical",
    statistic = everything() ~ "{n} ({p}%)"
  ) %>%
  add_p(test = everything() ~ chisq.test) %>%
  modify_header(statistic ~ "**chisq Statistic**") %>%
  modify_table_body(
    ~ .x %>%
      mutate(
        statistic = ifelse(
          !is.na(statistic),
          round(as.numeric(statistic), 2),
          NA)))

merged_tables_train <- tbl_merge(
  list(table1_train, table2_train),
  tab_spanner = c("All", "GC/Non-GC")
)

save_path <- file.path(
  Sys.getenv("USERPROFILE"),
  "Desktop",
  "Baseline Characteristics of the Participants from training set.docx")

ft <- as_flex_table(merged_tables_train)
doc <- read_docx() %>%
  body_add_flextable(ft)
print(doc, target = save_path)

### Baseline Characteristics of the Participants from Validation Set (2023–2024)
### table S3
library(dplyr)
library(gtsummary)
library(officer)
library(flextable)

table5_val <- val_QRA %>%
  dplyr::select(
    -SID,
    -outcome,
    -outcome_binary,
    -outcome_1,
    -age
  ) %>%
  tbl_summary(
    digits = list(all_categorical() ~ c(0, 2)),
    type = everything() ~ "categorical",
    statistic = everything() ~ "{n} ({p}%)"
  )


table6_val <- val_QRA %>%
  dplyr::select(
    -SID,
    -outcome,
    -outcome_1,
    -age
  ) %>%
  tbl_summary(
    by = outcome_binary,
    digits = list(all_categorical() ~ c(0, 2)),
    type = everything() ~ "categorical",
    statistic = everything() ~ "{n} ({p}%)"
  ) %>%
  add_p(test = everything() ~ chisq.test) %>%
  modify_header(statistic ~ "**chisq Statistic**") %>%
  modify_table_body(
    ~ .x %>%
      mutate(
        statistic = ifelse(
          !is.na(statistic),
          round(as.numeric(statistic), 2),
          NA)))

merged_tables_val <- tbl_merge(
  list(table5_val, table6_val),
  tab_spanner = c("All", "GC/Non-GC")
)

save_path <- file.path(
  Sys.getenv("USERPROFILE"),
  "Desktop",
  "Baseline Characteristics of the Participants from validation set.docx")

ft <- as_flex_table(merged_tables_val)
doc <- read_docx() %>%
  body_add_flextable(ft)
print(doc, target = save_path)

### Univariate Logistic Regression on the Training Set
### table S4
library(dplyr)
library(autoReg)
library(rrtable)
library(officer)
library(flextable)

# Set Reference Groups
subset_a1 <- train_QRA
subset_a1$age_group  <- relevel(factor(subset_a1$age_group),  ref = "40-49")
subset_a1$sex        <- relevel(factor(subset_a1$sex),        ref = "0")
subset_a1$education  <- relevel(factor(subset_a1$education),  ref = "3")
subset_a1$BMI_group  <- relevel(factor(subset_a1$BMI_group),  ref = ">=18.5")
subset_a1$smoking_status  <- relevel(factor(subset_a1$smoking_status),  ref = "0")
subset_a1$drinking_status <- relevel(factor(subset_a1$drinking_status), ref = "0")
subset_a1$pickled_food <- relevel(factor(subset_a1$pickled_food), ref = "0")
subset_a1$vegetable    <- relevel(factor(subset_a1$vegetable),    ref = "1")
subset_a1$fruit        <- relevel(factor(subset_a1$fruit),        ref = "1")
subset_a1$hot_food_tea <- relevel(factor(subset_a1$hot_food_tea), ref = "0")
subset_a1$history_of_gastroscopy <- relevel(
  factor(subset_a1$history_of_gastroscopy),
  ref = "1"
)
subset_a1$history_of_peptic_ulcer <- relevel(
  factor(subset_a1$history_of_peptic_ulcer),
  ref = "0"
)
subset_a1$upper_gastrointestinal_symptoms <- relevel(
  factor(subset_a1$upper_gastrointestinal_symptoms),
  ref = "0"
)
subset_a1$Family_history_of_GC_in_first_degree_relatives <- relevel(
  factor(subset_a1$Family_history_of_GC_in_first_degree_relatives),
  ref = "0"
)
subset_a1$HP_infection <- relevel(
  factor(subset_a1$HP_infection),
  ref = "0"
)

a1 <- subset_a1 %>%
  select(-SID, -outcome, -outcome_1, -age)

# Convert character/numeric variables
a1 <- a1 %>%
  mutate(across(where(is.character), as.factor)) %>%
  mutate(across(where(is.numeric), as.factor)) %>%
  mutate(GC_binary = as.numeric(as.character(GC_binary)))

cat("GC_binary type:", class(a1$GC_binary), "\n")
cat("GC_binary unique values:", unique(a1$GC_binary), "\n")

cat("Remaining column names:\n")
print(colnames(a1))


# Fit Logistic Regression Model
model <- glm(
  GC_binary ~ age_group + sex + education + BMI_group +
    smoking_status + drinking_status +
    pickled_food + vegetable + fruit + hot_food_tea +
    history_of_gastroscopy +
    history_of_peptic_ulcer +
    upper_gastrointestinal_symptoms +
    Family_history_of_GC_in_first_degree_relatives +
    HP_infection,
  data   = a1,
  family = "binomial"
)

# Export Univariate Results
result <- autoReg(
  model,
  uni = TRUE,
  threshold = 0.1
) %>%
  myft()

save_path <- file.path(
  Sys.getenv("USERPROFILE"),
  "Desktop",
  "Univariate logistic regression on the training set.docx")

read_docx() %>%
  body_add_flextable(result) %>%
  print(target = save_path)

### lasso + multi
### table 2
library(dplyr)
library(broom)
library(officer)
library(flextable)
library(glmnet)

factor_vars <- c(
  "age_group", "sex", "education", "BMI_group",
  "smoking_status", "drinking_status",
  "upper_gastrointestinal_symptoms", "history_of_gastroscopy",
  "vegetable", "fruit",
  "pickled_food", "hot_food_tea", "HP_infection")

a1[factor_vars] <- lapply(a1[factor_vars], factor)


x_matrix <- model.matrix(
  GC_binary ~ age_group + sex + education + BMI_group +
    smoking_status + drinking_status +
    upper_gastrointestinal_symptoms + history_of_gastroscopy +
    vegetable + fruit +
    pickled_food + hot_food_tea + HP_infection,
  data = a1
)[, -1] 


y_vector <- a1$GC_binary

set.seed(123)

cv_lasso <- cv.glmnet(
  x = x_matrix,
  y = y_vector,
  family = "binomial",
  alpha = 1,
  nfolds = 10)

# Optimal lambda (1-SE rule)
best_lambda <- cv_lasso$lambda.1se
cat("Selected lambda (lambda.1se):", round(best_lambda, 6), "\n")


lasso_coefs <- coef(cv_lasso, s = "lambda.1se")

lasso_coefs_df <- as.data.frame(as.matrix(lasso_coefs))
colnames(lasso_coefs_df) <- "lasso_beta"
lasso_coefs_df$term <- rownames(lasso_coefs_df)

selected_dummies <- lasso_coefs_df %>%
  filter(term != "(Intercept)", lasso_beta != 0) %>%
  pull(term)

cat("\nSelected dummy variables from LASSO:\n")
print(selected_dummies)

selected_vars <- unique(
  Filter(
    Negate(is.na),
    sapply(factor_vars, function(v) {
      if (any(startsWith(selected_dummies, v))) v else NA
    })
  )
)

cat("\nFinal selected predictors:\n")
print(selected_vars)

# Stop if no variables selected
if (length(selected_vars) == 0) {
  stop("No variables selected by LASSO. Please check data or lambda settings.")
}


# Multivariable logistic regression
formula_lasso <- as.formula(
  paste("GC_binary ~", paste(selected_vars, collapse = " + "))
)

final_model <- glm(
  formula_lasso,
  data = a1,
  family = binomial
)
coefs <- tidy(final_model)

# Select variables for risk scoring (positive and statistically significant predictors)
coefs_scoring <- coefs %>%
  filter(
    term != "(Intercept)",
    estimate > 0,
    p.value < 0.05
  )

# Define minimum beta as scoring reference
min_abs_beta <- min(abs(coefs_scoring$estimate))

min_beta_term <- coefs_scoring %>%
  filter(abs(estimate) == min_abs_beta) %>%
  pull(term)

cat("\nReference variable for scoring (1.0 point):", min_beta_term, "\n")
cat("Corresponding beta:", round(min_abs_beta, 3), "\n")

coefs_final <- coefs %>%
  mutate(
    Beta = round(estimate, 3),
    OR = round(exp(estimate), 2),
    `95% CI lower` = round(exp(estimate - 1.96 * std.error), 2),
    `95% CI upper` = round(exp(estimate + 1.96 * std.error), 2),
    p.value = ifelse(p.value < 0.001, "<0.001", round(p.value, 3)),
    Risk_score = ifelse(
      term %in% coefs_scoring$term,
      round(abs(estimate) / min_abs_beta, 1),
      NA
    )
  ) %>%
  select(
    term,
    Beta,
    OR,
    `95% CI lower`,
    `95% CI upper`,
    p.value,
    Risk_score
  )

# Export results
save_path <- file.path(
  Sys.getenv("USERPROFILE"),
  "Desktop",
  "LASSO + multivariable_logistic.docx")

read_docx() %>%
  body_add_par(
    paste0(
      "LASSO-selected variables (lambda.1se = ",
      round(best_lambda, 6),
      "): ",
      paste(selected_vars, collapse = " | ")
    ),
    style = "heading 2"
  ) %>%
  body_add_par(
    paste0(
      "Reference variable for risk scoring: ",
      min_beta_term,
      " (beta = ",
      round(min_abs_beta, 3),
      ")"
    ),
    style = "heading 2"
  ) %>%
  body_add_flextable(
    flextable(coefs_final)
  ) %>%
  print(target = save_path)

### calculating risk score for training set
library(dplyr)

# Scoring tables
score_tbls <- list(
  age_group                    = data.frame(age_group = c("40-49","50-59","60-69","70-74"), score = c(0, 1.8, 5.3, 7.3)),
  sex                          = data.frame(sex                          = c(0, 1),       score = c(0, 3.0)),
  education                    = data.frame(education                    = c(0, 1, 2, 3), score = c(3.4, 2.8, 2.4, 0)),
  smoking_status               = data.frame(smoking_status               = c(0, 1),       score = c(0, 1.0)),
  upper_gastrointestinal_symptoms = data.frame(upper_gastrointestinal_symptoms = c(0, 1), score = c(0, 2.2)),
  history_of_gastroscopy       = data.frame(history_of_gastroscopy       = c(0, 1),       score = c(4.7, 0)),
  vegetable                    = data.frame(vegetable                    = c(0, 1),       score = c(1.4, 0)),
  fruit                        = data.frame(fruit                        = c(0, 1),       score = c(1.1, 0)),
  HP_infection                 = data.frame(HP_infection                 = c(0, 1),       score = c(0, 1.4))
)

# Suffix names for each joined score column
suffixes <- c("s_age","s_sex","s_edu","s_smoke","s_ugi","s_endo","s_veg","s_fruit","s_hp")

# Coerce all join keys to consistent types
train_QRA <- train_QRA %>%
  mutate(across(c(sex, education, smoking_status,
                  upper_gastrointestinal_symptoms,
                  history_of_gastroscopy, vegetable, fruit, HP_infection),
                ~ as.numeric(as.character(.))),
         age_group = as.character(age_group))

# Join all score tables and compute total score
train_QRA <- purrr::reduce2(
  score_tbls, suffixes,
  function(df, tbl, suf) left_join(df, rename(tbl, !!suf := score), by = names(tbl)[1]),
  .init = train_QRA
) %>%
  mutate(riskscore = rowSums(across(all_of(suffixes)), na.rm = TRUE))

# Check for any unmatched rows (NA in any score column)
na_rows <- filter(train_QRA, if_any(all_of(suffixes), is.na))
if (nrow(na_rows) > 0) {
  cat("Warning:", nrow(na_rows), "row(s) with failed matches — check raw data:\n")
  print(select(na_rows, names(score_tbls)))
} else {
  cat("All rows matched successfully. No missing scores.\n")
}

### AUC and 95% CI  of training set
library(pROC)

roc_obj_train <- roc(train_QRA$GC_binary, train_QRA$riskscore)

# AUC
auc_value <- auc(roc_obj_train)
cat("AUC:", round(auc_value, 3), "\n")

# 95%CI
ci_auc <- ci.auc(roc_obj_train)
cat("95% CI:", round(ci_auc[1], 3), "-", round(ci_auc[3], 3), "\n")

### ROC curves for training set
### Figure 2a

library(ggplot2)

roc_data_train <- data.frame(
  TPR = rev(roc_obj_train$sensitivities),  
  FPR = rev(1 - roc_obj_train$specificities) 
)

roc_plot_train <- ggplot(roc_data_train, aes(x = FPR, y = TPR)) +
  geom_line(color = "#8B5FBF", linewidth = 1) +  
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray") + 
  labs(title = "ROC Curve (Training Set)",
       x = "1 - Specificity",
       y = "Sensitivity") +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),  
    panel.border = element_rect(color = "black", fill = NA), 
    axis.ticks = element_line(color = "black", linewidth = 0.5),  
    axis.ticks.length = unit(0.1, "cm"), 
    plot.background = element_rect(fill = "white")  
  ) +
  annotate("text", x = 0.6, y = 0.2, 
           label = paste("AUC =", round(auc_value, 3), 
                         "\n95% CI:", round(ci_auc[1], 3), "-", round(ci_auc[3], 3)), 
           size = 5, color = "black")

print(roc_plot_train)

### calculating risk score for validation set
library(dplyr)
library(purrr)

# Scoring tables
score_tbls <- list(
  age_group                       = data.frame(age_group                       = c("40-49","50-59","60-69","70-74"),                                                                                             score = c(0, 1.8, 5.3, 7.3)),
  sex                             = data.frame(sex                             = c(0, 1),       score = c(0, 3.0)),
  education                       = data.frame(education                       = c(0, 1, 2, 3), 
                                               score = c(3.4, 2.8, 2.4, 0)),
  smoking_status                  = data.frame(smoking_status                  = c(0, 1),       score = c(0, 1.0)),
  upper_gastrointestinal_symptoms = data.frame(upper_gastrointestinal_symptoms = c(0, 1),       score = c(0, 2.2)),
  history_of_gastroscopy          = data.frame(history_of_gastroscopy          = c(0, 1),       score = c(4.7, 0)),
  vegetable                       = data.frame(vegetable                       = c(0, 1),       score = c(1.4, 0)),
  fruit                           = data.frame(fruit                           = c(0, 1),       score = c(1.1, 0)),
  HP_infection                    = data.frame(HP_infection                    = c(0, 1),       score = c(0, 1.4))
)

suffixes <- c("s_age","s_sex","s_edu","s_smoke","s_ugi","s_endo","s_veg","s_fruit","s_hp")

# Coerce join keys to consistent types
val_QRA <- val_QRA %>%
  mutate(across(c(sex, education, smoking_status,
                  upper_gastrointestinal_symptoms,
                  history_of_gastroscopy, vegetable, fruit, HP_infection),
                ~ as.numeric(as.character(.))),
         age_group = as.character(age_group))

# Join all score tables and compute total score
val_QRA <- reduce2(
  score_tbls, suffixes,
  function(df, tbl, suf) left_join(df, rename(tbl, !!suf := score), by = names(tbl)[1]),
  .init = val_QRA
) %>%
  mutate(riskscore = rowSums(across(all_of(suffixes)), na.rm = TRUE))

# Check
na_rows <- filter(val_QRA, if_any(all_of(suffixes), is.na))
if (nrow(na_rows) > 0) {
  cat("Warning:", nrow(na_rows), "row(s) with failed matches — check raw data:\n")
  print(select(na_rows, names(score_tbls)))
} else {
  cat("All rows matched successfully. No missing scores.\n")
}

head(val_QRA$riskscore)

## AUC and 95% CI  of validation set
library(pROC)

roc_obj_val <- roc(val_QRA$GC_binary, val_QRA$riskscore)

# AUC
auc_value <- auc(roc_obj_val)
cat("AUC:", round(auc_value, 3), "\n")

# 95%CI
ci_auc <- ci.auc(roc_obj_val)
cat("95% CI:", round(ci_auc[1], 3), "-", round(ci_auc[3], 3), "\n")

### ROC curves for 3 regions
### Figure 2b

library(dplyr)
library(pROC)
library(ggplot2)

val_QRA <- val_QRA %>%
  mutate(region = case_when(
    city %in% c("Ningbo", "Zhoushan", "Taizhou", "Wenzhou") ~ "East",
    city %in% c("Hangzhou", "Jiaxing", "Shaoxing", "Huzhou") ~ "Central",
    city %in% c("Jinhua", "Quzhou", "Lishui") ~ "Southwest",
    TRUE ~ NA_character_
  ))

# ROC
roc_obj_val  <- roc(val_QRA$GC_binary, val_QRA$riskscore)
roc_east     <- roc(val_QRA$GC_binary[val_QRA$region == "East"],
                    val_QRA$riskscore[val_QRA$region == "East"])
roc_central  <- roc(val_QRA$GC_binary[val_QRA$region == "Central"],
                    val_QRA$riskscore[val_QRA$region == "Central"])
roc_southwest <- roc(val_QRA$GC_binary[val_QRA$region == "Southwest"],
                     val_QRA$riskscore[val_QRA$region == "Southwest"])

# AUC + 95% CI
auc_all       <- auc(roc_obj_val);   ci_all       <- ci.auc(roc_obj_val)
auc_east      <- auc(roc_east);      ci_east      <- ci.auc(roc_east)
auc_central   <- auc(roc_central);   ci_central   <- ci.auc(roc_central)
auc_southwest <- auc(roc_southwest); ci_southwest <- ci.auc(roc_southwest)

# ROC data
roc_data_val <- data.frame(
  FPR = c(1 - roc_obj_val$specificities,
          1 - roc_east$specificities,
          1 - roc_central$specificities,
          1 - roc_southwest$specificities),
  TPR = c(roc_obj_val$sensitivities,
          roc_east$sensitivities,
          roc_central$sensitivities,
          roc_southwest$sensitivities),
  Model = rep(c("Overall", "East", "Central", "Southwest"),
              times = c(length(roc_obj_val$sensitivities),
                        length(roc_east$sensitivities),
                        length(roc_central$sensitivities),
                        length(roc_southwest$sensitivities)))
)

# labels
model_labels <- c(
  paste0("Overall: ",   sprintf("%.3f", auc_all),
         " (", sprintf("%.3f", ci_all[1]),       "-", sprintf("%.3f", ci_all[3]),       ")"),
  paste0("East: ",      sprintf("%.3f", auc_east),
         " (", sprintf("%.3f", ci_east[1]),      "-", sprintf("%.3f", ci_east[3]),      ")"),
  paste0("Central: ",   sprintf("%.3f", auc_central),
         " (", sprintf("%.3f", ci_central[1]),   "-", sprintf("%.3f", ci_central[3]),   ")"),
  paste0("Southwest: ", sprintf("%.3f", auc_southwest),
         " (", sprintf("%.3f", ci_southwest[1]), "-", sprintf("%.3f", ci_southwest[3]), ")")
)

# factor
roc_data_val$Model <- factor(
  roc_data_val$Model,
  levels = c("Overall", "East", "Central", "Southwest"),
  labels = model_labels
)

# colors
my.cols <- c("#8B5FBF",  
             "#1f77b4", 
             "#2ca02c",  
             "#ff7f0e")  

# plotting
roc_plot_val <- ggplot(roc_data_val, aes(x = FPR, y = TPR, color = Model)) +
  geom_line(linewidth = 1.2) +
  geom_abline(slope = 1, intercept = 0,
              linetype = "dashed", color = "gray") +
  scale_color_manual(values = my.cols) +
  scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
  scale_y_continuous(limits = c(0, 1), expand = c(0, 0)) +
  labs(title = "ROC Curves (Validation Set)",
       x = "1 - Specificity",
       y = "Sensitivity",
       color = "Group: AUC (95% CI)") +
  theme_minimal() +
  theme(
    panel.grid       = element_blank(),
    panel.border     = element_rect(color = "black", fill = NA),
    axis.ticks       = element_line(color = "black", linewidth = 0.5),
    axis.ticks.length = unit(0.1, "cm"),
    plot.background  = element_rect(fill = "white"),
    legend.position  = c(0.7, 0.25)
  )

print(roc_plot_val)

### validation set: risk stratification
### table 3
library(dplyr)
library(officer)
library(flextable)

# Recode outcome into two broad categories
val_QRA <- val_QRA %>%
  mutate(
    outcome = case_when(
      outcome %in% c("GC", "non-epithelial tumor") ~ "GC",
      outcome %in% c("inflammation", "normal")    ~ "inflammation/normal",
      TRUE ~ outcome
    ))

# Compute quartile boundaries from training set
quartiles <- quantile(train_QRA$riskscore, probs = seq(0, 1, 0.25), na.rm = TRUE)
print(quartiles)

# Assign validation set into Q1-Q4 using training set boundaries
val_QRA$group <- cut(val_QRA$riskscore,
                     breaks         = quartiles,
                     labels         = c("Q1","Q2","Q3","Q4"),
                     include.lowest = TRUE,
                     right          = TRUE)
table(val_QRA$group)

# Cross-tabulate group vs outcome
table_result <- table(val_QRA$group, val_QRA$outcome)
df_result    <- as.data.frame.matrix(table_result)
df_result$total <- rowSums(df_result)

df_prop_result       <- as.data.frame.matrix(prop.table(table_result, 1) * 100)
df_prop_result$total <- df_result$total

# Outcome categories of interest
columns_of_interest <- c("GC", "LGIN", "HGIN", "GPC", "inflammation/normal", "others")

# Warn
missing_cols <- setdiff(columns_of_interest, colnames(df_result))
if (length(missing_cols) > 0) {
  cat("Warning: the following outcome levels were not found — check unique values of outcome:\n")
  print(missing_cols)
}

# Build score range labels from quartile boundaries
score_ranges <- paste0(round(quartiles[-length(quartiles)], 1), "-",
                       round(quartiles[-1], 1))

# Assemble output table
output <- data.frame(
  Risk_stratum = rownames(df_result),
  Score_range  = score_ranges,
  Total_n      = df_result$total
)
for (col in columns_of_interest) {
  output[[paste0(col, ".n")]] <- df_result[[col]]
  output[[paste0(col, ".%")]] <- round(df_prop_result[[col]], 2)
}

print(output)

#### Extract the target populations and risk score calculations for the 6 external models

### Eom_male_model
library(readxl)
library(dplyr)
library(tidyr)
library(gtsummary)
library(flextable)
library(lubridate)

Eom_male_raw <- QRA_saved %>%
  filter(
    sex            == 1,
    age            >= 40,
    age            <= 74,
    participate_year %in% c(2023, 2024)
  ) %>%
  select(
    SID,
    participate_year,
    age,
    BMI,
    Family_history_of_Cancer_in_first_degree_relatives,
    alcohol_day,                              
    `Cigarettes_Per_Day(1_pack=20_cigarettes)`,
    outcome,
    outcome_1,
    GC_binary
  )

Eom_male <- Eom_male_raw %>%
  
  mutate(
    #
    `Cigarettes_Per_Day(1_pack=20_cigarettes)` = ifelse(
      is.na(`Cigarettes_Per_Day(1_pack=20_cigarettes)`),
      0,
      `Cigarettes_Per_Day(1_pack=20_cigarettes)`
    ),
    
    alcohol_day = ifelse(
      is.na(alcohol_day),
      0,
      alcohol_day
    ),
    
    # outcome
    outcome = case_when(
      outcome %in% c("GC", "non-epithelial tumor") ~ "GC",
      outcome %in% c("inflammation", "normal")    ~ "inflammation/normal",
      TRUE ~ outcome),
    
    # BMI_cat
    BMI_cat = cut(
      BMI,
      breaks = c(-Inf, 18.5, 22.9, 24.9, Inf),
      labels = c("<18.5", "18.5–22.9", "23.0–24.9", "≥25.0"),
      right  = TRUE),
    
    # smoke_cat
    smoke_cat = cut(
      `Cigarettes_Per_Day(1_pack=20_cigarettes)`,
      breaks = c(-1, 0, 9, 19, Inf),
      labels = c(
        "Never",
        "Current_<0.5pack",
        "Current_0.5–1pack",
        "Current_≥1pack" )),
    
    # alcohol_cat
    alcohol_cat = cut(
      alcohol_day,
      breaks = c(-0.01, 0, 14.9, 24.9, Inf),
      labels = c("0", "1–14.9", "15–24.9", "≥25")),
    
    # other 
    meal_regularity   = "Regular",
    salt_preference   = "Not salty",
    physical_activity = "None"
  )

#
compute_PI_male <- function(data) {
  age_centered <- data$age - 45.08
  age_sq_centered <- (data$age - 45.08)^2 - 109.7040
  
  # PI
  PI <- 0 +
    0.1050 * age_centered +
    (-0.0014) * age_sq_centered +
    
    # BMI（ref：18.5–22.9）
    0.1269  * (ifelse(data$BMI_cat == "<18.5", 1, 0)       - 0.0244) +
    (-0.0847)* (ifelse(data$BMI_cat == "23.0–24.9", 1, 0)  - 0.2832) +
    (-0.1109)* (ifelse(data$BMI_cat == "≥25.0", 1, 0)      - 0.2843) +
    
    # Family_history_of_Cancer_in_first_degree_relatives
    0.2640  * (data$Family_history_of_Cancer_in_first_degree_relatives    - 0.1431) +
    
    # Meal regularity（ref：Regular）
    0.0301  * (ifelse(data$meal_regularity == "Intermediate", 1, 0) - 0.3306) +
    0.0666  * (ifelse(data$meal_regularity == "Irregular", 1, 0)     - 0.0857) +
    
    # Salt preference（ref：Not salty）
    0.0255  * (ifelse(data$salt_preference == "Intermediate", 1, 0) - 0.6264) +
    0.0836  * (ifelse(data$salt_preference == "Salty", 1, 0)         - 0.2125) +
    
    # Alcohol consumption（ref：0）
    0.0218  * (ifelse(data$alcohol_cat == "1–14.9", 1, 0)   - 0.2858) +
    0.0778  * (ifelse(data$alcohol_cat == "15–24.9", 1, 0)  - 0.1747) +
    0.1856  * (ifelse(data$alcohol_cat == "≥25", 1, 0)      - 0.2391) +
    
    # Smoking（ref：Never）
    0.2132  * (ifelse(data$smoke_cat == "Current_<0.5pack", 1, 0)     - 0.0933) +
    0.2997  * (ifelse(data$smoke_cat == "Current_0.5–1pack", 1, 0)    - 0.3261) +
    0.3587  * (ifelse(data$smoke_cat == "Current_≥1pack", 1, 0)       - 0.1355) +
    
    # Physical activity（ref：None）
    0.0010  * (ifelse(data$physical_activity == "Light", 1, 0)        - 0.1592) +
    (-0.0513)* (ifelse(data$physical_activity == "Moderate/High", 1, 0) - 0.3589)
  
  return(PI)
}

# risk score
Eom_male$PI <- compute_PI_male(Eom_male)
S_t_male <- 0.9939406
Eom_male$riskscore <- 1 - S_t_male ^ exp(Eom_male$PI)

### Eom_female model
library(dplyr)

Eom_female <- QRA_saved %>%
  filter(
    sex == 0,
    age >= 40,
    age <= 74,
    participate_year %in% c(2023, 2024))

### BMI_cat
Eom_female$BMI_cat <- cut(Eom_female$BMI,
                          breaks = c(-Inf, 18.5, 22.9, 24.9, Inf),
                          labels = c("<18.5", "18.5–22.9", "23.0–24.9", "≥25.0"))

### alcohol_cat
Eom_female$alcohol_cat <- cut(Eom_female$alcohol_day,
                              breaks = c(-0.01, 0, 14.9, Inf),
                              labels = c("0", "1–14.9", "≥15"))

Eom_female$alcohol_cat[is.na(Eom_female$alcohol_day) & Eom_female$drinking_status == "0"] <- "0"

### smoke_cat
Eom_female$smoke_cat <- ifelse(Eom_female$smoking_status == "1", "Current", "Never")

### salt_preference
Eom_female$salt_preference <- "Not salty"

### selected
Eom_female <- Eom_female %>%
  select(SID, age, BMI, BMI_cat, Family_history_of_Cancer_in_first_degree_relatives, drinking_status,
         alcohol_day, alcohol_cat, smoking_status, smoke_cat,
         salt_preference, outcome, outcome_1, GC_binary)

# outcome
Eom_female <- Eom_female %>%
  mutate(
    outcome = case_when(
      outcome %in% c("GC", "non-epithelial tumor") ~ "GC",
      outcome %in% c("inflammation", "normal") ~ "inflammation/normal",
      TRUE ~ outcome
    ))

compute_PI_female <- function(data) {
  age_centered <- data$age - 48.74
  age_sq_centered <- (data$age - 48.74)^2 - 121.1973
  
  # PI
  PI <- 0 +
    0.0692 * age_centered +
    (-0.006) * age_sq_centered +
    
    # BMI（ref：18.5–22.9）
    0.1487  * (ifelse(data$BMI_cat == "<18.5", 1, 0)       - 0.0393) +
    (-0.0071)* (ifelse(data$BMI_cat == "23.0–24.9", 1, 0)  - 0.2426) +
    (-0.0347)* (ifelse(data$BMI_cat == "≥25.0", 1, 0)      - 0.2865) +
    
    # Family_history_of_Cancer_in_first_degree_relatives
    0.2424  * (data$Family_history_of_Cancer_in_first_degree_relatives   - 0.1531) +
    
    # Salt preference（ref：Not salty）
    0.0052  * (ifelse(data$salt_preference == "Intermediate", 1, 0) - 0.6760) +
    0.0862  * (ifelse(data$salt_preference == "Salty", 1, 0)         - 0.1643) +
    
    # Alcohol consumption（ref：0）
    (-0.0286)  * (ifelse(data$alcohol_cat == "1–14.9", 1, 0)   - 0.1256) +
    0.1502  * (ifelse(data$alcohol_cat == "≥15", 1, 0)  - 0.0223) +
    
    # Smoking（ref：Never）
    0.2291  * (ifelse(data$smoke_cat == "Current", 1, 0)     - 0.0453) 
  
  return(PI)
}

#### risk score
S0_female <- 0.9961374
Eom_female$PI <- compute_PI_female(Eom_female)
Eom_female$riskscore <- 1 - S0_female ^ exp(Eom_female$PI)

### Oh model
library(dplyr)

Oh <- QRA_saved[QRA_saved$age >= 40 & QRA_saved$age <= 74 &  QRA_saved$history_of_gastroscopy == "1", ]
Oh <- Oh %>%  filter(participate_year %in% c(2023, 2024))

# select variables
Oh <- Oh[, c(
  "SID", "age", "sex",
  "smoking_status",
  "liquor_high_freq（≥40°）",
  "liquor_high_freq（<40°）",
  "Rice_Wine_Freq",
  "Red_Wine_Freq",
  "Beer_Freq",
  "Family_history_of_Cancer_in_first_degree_relatives",
  "Familymember_Cancer_Type",                          
  "history_of_gastroscopy",
  "diagnosis_detail",
  "outcome",
  "outcome_1",
  "GC_binary")]

freq_matrix <- Oh[, c(
  "liquor_high_freq（≥40°）",
  "liquor_high_freq（<40°）",
  "Rice_Wine_Freq",
  "Red_Wine_Freq",
  "Beer_Freq")]

Oh$All_alcohol_Freq <- apply(freq_matrix, 1, function(x) {
  x_non_na <- na.omit(x)
  if (length(x_non_na) == 0) {
    return(NA)
  } else {
    num_prefix <- as.numeric(sub("=.*", "", x_non_na))
    x_non_na[which.min(num_prefix)]
  }
})

Oh$All_alcohol_Freq_cat <- ifelse(
  is.na(Oh$All_alcohol_Freq) | Oh$All_alcohol_Freq == "4=<=1 day/week",
  "<2 days/week",
  ">=2 days/week"
)

# Familymember_Cancer_Type
Oh$Familymember_Cancer_Type <- ifelse(
  is.na(Oh$Familymember_Cancer_Type),
  "None",
  ifelse(Oh$Familymember_Cancer_Type == "5=Gastric Cancer",
         "GC",
         "other cancer"))

# outcome
Oh <- Oh %>%
  mutate(
    outcome = case_when(
      outcome %in% c("GC", "non-epithelial tumor") ~ "GC",
      outcome %in% c("inflammation", "normal") ~ "inflammation/normal",
      TRUE ~ outcome
    ))

# risk score
library(dplyr)

Oh$score_endoscopy<- case_when(
  grepl("1=Esophageal Low-Grade Dysplasia|2=Barrett's Esophagus|3=Gastric Intestinal Metaplasia|4=Gastric Low-Grade Dysplasia", Oh$diagnosis_detail) ~ 8,
  grepl("5=Atrophic Gastritis", Oh$diagnosis_detail) ~ 4,
  is.na(Oh$diagnosis_detail) | Oh$diagnosis_detail == "" ~ 0,
  TRUE ~ 0  
  # 6/7 are 0
)

# age
Oh$score_age <- ifelse(Oh$age >= 50, 1, 0)

# score_alcohol
Oh$score_alcohol <- ifelse(Oh$All_alcohol_Freq_cat == ">=2 days/week", 1, 0)

# score_smoke
Oh$score_smoke <- ifelse(Oh$smoking_status == "1", 1, 0)

# score_family
Oh$score_family <- case_when(
  Oh$Familymember_Cancer_Type == "GC" ~ 3,
  Oh$Familymember_Cancer_Type == "other cancer" ~ 1,
  Oh$Familymember_Cancer_Type == "None" ~ 0,
  TRUE ~ 0 
)

#
Oh$riskscore <- Oh$score_age +
  Oh$score_alcohol +
  Oh$score_smoke +
  Oh$score_family +
  Oh$score_endoscopy

score_to_risk <- data.frame(
  riskscore = 0:14,
  risk_5yr = c(0.03, 0.03, 0.05, 0.06, 0.08, 0.14, 0.20, 0.27,
               0.33, 0.45, 0.74, 1.05, 1.24, 1.38, 2.00)  )

Oh <- Oh %>%
  left_join(score_to_risk, by = "riskscore")
Oh$risk_5yr_label <- paste0(Oh$risk_5yr, "%")

### zhu model

library(dplyr)
zhu <- QRA_saved[, c("SID", "outcome", "outcome_1","GC_binary", "age", "sex", "education", "BMI_group",
                     "smoking_pack_years", "drinking_status", "vegetable_fruit", "pickled_food",
                     "Family_history_of_Cancer_in_first_degree_relatives", "history_of_peptic_ulcer","participate_year")]
zhu <- zhu %>%  filter(participate_year %in% c(2023, 2024))

# age_group
zhu <- zhu %>%
  mutate(
    age_group = cut(
      age,
      breaks = c(-Inf, 45, 50, 55, 60, 65, 70, Inf),
      labels = c("40-44", "45-49", "50-54", "55-59", "60-64", "65-69", "70-75"),
      include.lowest = TRUE, right = FALSE
    )
  ) %>%
  select(-age)
table(zhu$age_group)

# smoking_pack_years_cat
zhu <- zhu %>%
  mutate(
    smoking_pack_years_cat = case_when(
      is.na(smoking_pack_years)        ~ "0",
      smoking_pack_years >= 20         ~ "≥20",
      smoking_pack_years < 20          ~ "<20"
    )
  )

zhu <- zhu %>%
  mutate(
    smoking_pack_years_cat = factor(
      smoking_pack_years_cat,
      levels = c("0", "<20", "≥20")
    )
  )

# outcome 
zhu <- zhu %>%
  mutate(
    outcome = case_when(
      outcome %in% c("GC", "non-epithelial tumor") ~ "GC",
      outcome %in% c("inflammation", "normal") ~ "inflammation/normal",
      TRUE ~ outcome
    ))

age_group_scores  <- data.frame(age_group         = c("40-44","45-49","50-54","55-59","60-64","65-69","70-75"),
                                score         = c(0, 4.6, 8.6, 13.2, 16.5, 18.8, 21.1))
sex_scores           <- data.frame(sex            = c(0, 1),          score = c(0, 8.6))
education_scores     <- data.frame(education      = c(0, 1, 2, 3),   score = c(6.6, 5.3, 4.0, 0))
BMI_group_scores     <- data.frame(BMI_group                = c("<18.5",">=18.5"), score = c(2.5, 0))
smoking_scores       <- data.frame(smoking_pack_years_cat        = c("0", "<20", "≥20"), score = c(0, 1.2, 2.2))
drinking_scores      <- data.frame(drinking_status               = c(0, 1),          score = c(0, 1.7))
vegetable_fruit_scores <- data.frame(vegetable_fruit             = c(0, 1),        score = c(1.0, 0))
pickled_food_scores  <- data.frame(pickled_food                  = c(0, 1),          score = c(0, 4))
Family_history_of_Cancer_in_first_degree_relatives_scores <- data.frame(Family_history_of_Cancer_in_first_degree_relatives    = c(0, 1),          score = c(0, 4.0))
history_of_peptic_ulcer_scores  <- data.frame(history_of_peptic_ulcer   = c(0, 1),          score = c(0, 4.6))  

zhu <- zhu %>%
  mutate(
    age_group                        = as.character(age_group),
    sex                              = as.numeric(sex),
    BMI_group                        = as.character(BMI_group),
    education                        = as.numeric(education),
    smoking_pack_years_cat           = as.character(smoking_pack_years_cat),   
    drinking_status                  = as.numeric(drinking_status),
    vegetable_fruit                  = as.numeric(vegetable_fruit),
    pickled_food                     = as.numeric(pickled_food),
    Family_history_of_Cancer_in_first_degree_relatives =  as.numeric(Family_history_of_Cancer_in_first_degree_relatives),
    history_of_peptic_ulcer          = as.numeric(history_of_peptic_ulcer)
  )

## risk score
zhu <- zhu %>%
  rowwise() %>%
  mutate(
    riskscore = sum(
      age_group_scores$score[age_group_scores$age_group == age_group],
      sex_scores$score[sex_scores$sex == sex],
      BMI_group_scores$score[BMI_group_scores$BMI_group == BMI_group],
      education_scores$score[education_scores$education == education],
      smoking_scores$score[smoking_scores$smoking_pack_years_cat == smoking_pack_years_cat],
      drinking_scores$score[drinking_scores$drinking_status == drinking_status],
      vegetable_fruit_scores$score[vegetable_fruit_scores$vegetable_fruit == vegetable_fruit],
      pickled_food_scores$score[pickled_food_scores$pickled_food == pickled_food],
      Family_history_of_Cancer_in_first_degree_relatives_scores$score[Family_history_of_Cancer_in_first_degree_relatives_scores$Family_history_of_Cancer_in_first_degree_relatives == Family_history_of_Cancer_in_first_degree_relatives],
      history_of_peptic_ulcer_scores$score[history_of_peptic_ulcer_scores$history_of_peptic_ulcer == history_of_peptic_ulcer],
      na.rm = TRUE)
  ) %>%
  ungroup()

### zhou model

zhou <- QRA_saved[, c("SID", "outcome", "outcome_1","GC_binary","participate_year", "age", "sex",
                      "Cigarettes_Per_Day(1_pack=20_cigarettes)",
                      "drinking_status", "liquor_high_freq（≥40°）",
                      "BMI_group", "pickled_food_1","Family_history_of_GC_in_first_degree_relatives")]

zhou <- zhou %>%  filter(participate_year %in% c(2023, 2024))

zhou <- zhou[zhou$age >= 45 & zhou$age < 70, ]

zhou <- zhou %>%
  mutate(
    age_group = cut(
      age,
      breaks = c(-Inf, 50, 55, 60, 65, Inf),
      labels = c("45-49", "50-54", "55-59", "60-64", "65-69"),
      include.lowest = TRUE,
      right = FALSE
    )
  )

table(zhou$age_group)

zhou$smoking <- ifelse(
  is.na(zhou$`Cigarettes_Per_Day(1_pack=20_cigarettes)`) |
    zhou$`Cigarettes_Per_Day(1_pack=20_cigarettes)` < 1,
  0,
  1
)

zhou$drinking <- ifelse(
  zhou$`liquor_high_freq（≥40°）` %in%
    c("1=Every day", "2=4-6 days/week", "3=2-3 days/week"),
  1, 0
)

zhou$pickled_food <- ifelse(
  zhou$pickled_food_1 %in% c("1=Every day", "2=4-6 days/week", "3=2-3 days/week"), 1, 0)

table(zhou$pickled_food)

# select variables
zhou <- zhou[, c("SID", "outcome", "outcome_1","GC_binary",
                 "age_group", "sex", "Family_history_of_GC_in_first_degree_relatives",
                 "smoking", "drinking", "BMI_group", "pickled_food")]


age_group_scores    <- data.frame(age_group          = c("45-49","50-54","55-59","60-64","65-69"),
                                  score          = c(0, 1, 2, 3, 4))
sex_scores             <- data.frame(sex             = c(0, 1),    score = c(0, 2))
fami_Gastric_ca_scores <- data.frame(Family_history_of_GC_in_first_degree_relatives = c(0, 1),    score = c(0, 1))
smoking_scores         <- data.frame(smoking         = c(0, 1),    score = c(0, 1))
drinking_scores        <- data.frame(drinking        = c(0, 1),    score = c(0, 1))
BMI_group_scores            <- data.frame(BMI_group  = c("<18.5",">=18.5"), score = c(1, 0))
pickled_food_scores    <- data.frame(pickled_food    = c(0, 1),    score = c(0, 1))

zhou <- zhou %>%
  mutate(
    age_group    = as.character(age_group),
    sex             = as.numeric(sex),
    Family_history_of_GC_in_first_degree_relatives = as.numeric(Family_history_of_GC_in_first_degree_relatives),
    smoking         = as.numeric(smoking),              
    drinking        = as.numeric(drinking),
    BMI_group       = as.character(BMI_group),
    pickled_food    = as.numeric(pickled_food))

# risk score
zhou <- zhou %>%
  rowwise() %>%
  mutate(
    riskscore = sum(
      age_group_scores$score[age_group_scores$age_group == age_group],
      sex_scores$score[sex_scores$sex == sex],
      fami_Gastric_ca_scores$score[fami_Gastric_ca_scores$Family_history_of_GC_in_first_degree_relatives == Family_history_of_GC_in_first_degree_relatives],
      smoking_scores$score[smoking_scores$smoking == smoking],
      drinking_scores$score[drinking_scores$drinking == drinking],
      BMI_group_scores$score[BMI_group_scores$BMI_group == BMI_group],
      pickled_food_scores$score[pickled_food_scores$pickled_food == pickled_food],
      na.rm = TRUE
    )
  ) %>%
  ungroup()

# outcome
zhou <- zhou %>%
  mutate(
    outcome = case_when(
      outcome %in% c("GC", "non-epithelial tumor") ~ "GC",
      outcome %in% c("inflammation", "normal") ~ "inflammation/normal",
      TRUE ~ outcome
    ))

### cao model

library(dplyr)

a1 <- QRA_saved %>%
  filter(grepl("4=Esophageal Cancer|5=Gastric Cancer",
               Familymember_Cancer_Type, ignore.case = TRUE)) %>%
  select(SID)

cao <- QRA_saved[, c("SID", "age", "outcome", "outcome_1", "GC_binary",
                     "participate_year",
                     "smoking_pack_years", "alcohol_day",
                     "pickled_food_1", "hot_food_tea",
                     "Dysphagia", "Vomiting", "GERD", "Dyspepsia",
                     "diagnosis_detail")]
cao <- cao %>%
  filter(participate_year %in% c(2023, 2024),
         age >= 40, age < 70)

cao <- cao %>%
  mutate(
    smoking_pack_years_cat = case_when(
      is.na(smoking_pack_years)        ~ "0",
      smoking_pack_years >= 20         ~ "≥20",
      smoking_pack_years < 20          ~ "<20"
    )
  )

cao <- cao %>%
  mutate(
    # outcome 
    outcome = case_when(
      outcome %in% c("GC", "non-epithelial tumor")   ~ "GC",
      outcome %in% c("inflammation", "normal")       ~ "inflammation/normal",
      TRUE                                           ~ outcome
    ),
    
    # drinking
    alcohol_day_cat = ifelse(is.na(alcohol_day) | alcohol_day < 28, 0, 1),
    
    # history of gastric
    history_of_gastric = ifelse(
      grepl("5=Atrophic Gastritis|6=Chronic Gastric/Duodenal Ulcer",
            diagnosis_detail), 2, 0
    ),
    # fami_upper_ca
    fami_upper_ca = if_else(SID %in% a1$SID, 2, 0),
    
    # smoking
    smoking_pack_years_cat = ifelse(smoking_pack_years_cat == "≥20", 1, 0),
    
    # pickled_food
    pickled_food_1 = ifelse(
      pickled_food_1 %in% c("1=Every day", "2=4-6 days/week", "3=2-3 days/week"), 1, 0
    ),
    # hot_food_tea
    hot_food_tea = ifelse(hot_food_tea == "1", 1, 0),
    
    # UGI_symptoms
    UGI_symptoms = ifelse(
      Dysphagia != 0 | Vomiting != 0 | GERD != 0 | Dyspepsia != 0, 2, 0
    ),
    
    # UGI symptoms in detail
    Dysphagia = ifelse(Dysphagia != 0, 2, 0),
    Vomiting  = ifelse(Vomiting  != 0, 2, 0),
    GERD      = ifelse(GERD      != 0, 2, 0),
    Dyspepsia = ifelse(Dyspepsia != 0, 2, 0)
  )

# score
smoking_pack_years_cat_scores <- data.frame(smoking_pack_years_cat = c(0, 1),        score = c(0, 1))
alcohol_day_cat_scores        <- data.frame(alcohol_day_cat        = c(0, 1),        score = c(0, 1))
pickled_food_1_scores         <- data.frame(pickled_food_1       = c(0, 1),        score = c(0, 1))
hot_food_tea_scores           <- data.frame(hot_food_tea           = c(0, 1),        score = c(0, 1))
fami_upper_ca_scores          <- data.frame(fami_upper_ca          = c(0, 2),        score = c(0, 2))
UGI_symptoms_scores           <- data.frame(UGI_symptoms           = c(0, 2),        score = c(0, 2))
Dysphagia_scores              <- data.frame(Dysphagia              = c(0, 2),        score = c(0, 2))
Vomiting_scores               <- data.frame(Vomiting               = c(0, 2),        score = c(0, 2))
GERD_scores                   <- data.frame(GERD                   = c(0, 2),        score = c(0, 2))
Dyspepsia_scores              <- data.frame(Dyspepsia              = c(0, 2),        score = c(0, 2))
history_of_gastric_scores     <- data.frame(history_of_gastric     = c(0, 2),        score = c(0, 2))

# risk score
cao <- cao %>%
  rowwise() %>%
  mutate(
    riskscore = sum(
      smoking_pack_years_cat_scores$score[smoking_pack_years_cat_scores$smoking_pack_years_cat == smoking_pack_years_cat],
      alcohol_day_cat_scores$score[alcohol_day_cat_scores$alcohol_day_cat                     == alcohol_day_cat],
      pickled_food_1_scores$score[pickled_food_1_scores$pickled_food_1                        == pickled_food_1],
      hot_food_tea_scores$score[hot_food_tea_scores$hot_food_tea                              == hot_food_tea],
      fami_upper_ca_scores$score[fami_upper_ca_scores$fami_upper_ca                           == fami_upper_ca],
      UGI_symptoms_scores$score[UGI_symptoms_scores$UGI_symptoms                              == UGI_symptoms],
      Dysphagia_scores$score[Dysphagia_scores$Dysphagia                                       == Dysphagia],
      Vomiting_scores$score[Vomiting_scores$Vomiting                                          == Vomiting],
      GERD_scores$score[GERD_scores$GERD                                                      == GERD],
      Dyspepsia_scores$score[Dyspepsia_scores$Dyspepsia                                       == Dyspepsia],
      history_of_gastric_scores$score[history_of_gastric_scores$history_of_gastric            == history_of_gastric],
      na.rm = TRUE
    )
  ) %>%
  ungroup()

cao <- cao %>%
  select(SID, outcome, outcome_1, GC_binary,
         smoking_pack_years_cat, alcohol_day_cat,
         pickled_food_1, hot_food_tea,
         fami_upper_ca, UGI_symptoms,
         Dysphagia, Vomiting, GERD, Dyspepsia,
         history_of_gastric, riskscore)

### calculating AUC and 95% CI for 6 external models 
library(pROC)

# GC_binary_new（GC + HGIN）
Eom_male$GC_binary_new   <- ifelse(Eom_male$outcome   %in% c("GC", "HGIN"), 1, 0)
Eom_female$GC_binary_new <- ifelse(Eom_female$outcome %in% c("GC", "HGIN"), 1, 0)
Oh$GC_binary_new         <- ifelse(Oh$outcome         %in% c("GC", "HGIN"), 1, 0)
zhu$GC_binary_new        <- ifelse(zhu$outcome        %in% c("GC", "HGIN"), 1, 0)
zhou$GC_binary_new       <- ifelse(zhou$outcome       %in% c("GC", "HGIN"), 1, 0)
cao$GC_binary_new        <- ifelse(cao$outcome        %in% c("GC", "HGIN"), 1, 0)

## endpoint: GC
roc_male_gc   <- roc(response = Eom_male$GC_binary,   predictor = Eom_male$riskscore)
roc_female_gc <- roc(response = Eom_female$GC_binary, predictor = Eom_female$riskscore)
roc_Oh_gc     <- roc(response = Oh$GC_binary,         predictor = Oh$riskscore)
roc_zhu_gc    <- roc(response = zhu$GC_binary,        predictor = zhu$riskscore)
roc_zhou_gc   <- roc(response = zhou$GC_binary,       predictor = zhou$riskscore)
roc_cao_gc    <- roc(response = cao$GC_binary,        predictor = cao$riskscore)

## endpoint: GC + HGIN
roc_male_new   <- roc(response = Eom_male$GC_binary_new,   predictor = Eom_male$riskscore)
roc_female_new <- roc(response = Eom_female$GC_binary_new, predictor = Eom_female$riskscore)
roc_Oh_new     <- roc(response = Oh$GC_binary_new,         predictor = Oh$riskscore)
roc_zhu_new    <- roc(response = zhu$GC_binary_new,        predictor = zhu$riskscore)
roc_zhou_new   <- roc(response = zhou$GC_binary_new,       predictor = zhou$riskscore)
roc_cao_new    <- roc(response = cao$GC_binary_new,        predictor = cao$riskscore)

## endpoint: GC
auc(roc_male_gc);   ci.auc(roc_male_gc)
auc(roc_female_gc); ci.auc(roc_female_gc)
auc(roc_Oh_gc);     ci.auc(roc_Oh_gc)
auc(roc_zhu_gc);    ci.auc(roc_zhu_gc)
auc(roc_zhou_gc);   ci.auc(roc_zhou_gc)
auc(roc_cao_gc);    ci.auc(roc_cao_gc)

## endpoint: GC + HGIN
auc(roc_male_new);   ci.auc(roc_male_new)
auc(roc_female_new); ci.auc(roc_female_new)
auc(roc_Oh_new);     ci.auc(roc_Oh_new)
auc(roc_zhu_new);    ci.auc(roc_zhu_new)
auc(roc_zhou_new);   ci.auc(roc_zhou_new)
auc(roc_cao_new);    ci.auc(roc_cao_new)

### plotting ROC curves 
### Figure 7a
## GC

auc_gc <- auc(roc_male_gc); ci_gc <- ci.auc(roc_male_gc)
auc_gc_female <- auc(roc_female_gc); ci_gc_female <- ci.auc(roc_female_gc)
auc_oh <- auc(roc_Oh_gc); ci_oh <- ci.auc(roc_Oh_gc)
auc_zhu <- auc(roc_zhu_gc); ci_zhu <- ci.auc(roc_zhu_gc)
auc_zhou <- auc(roc_zhou_gc); ci_zhou <- ci.auc(roc_zhou_gc)
auc_cao <- auc(roc_cao_gc); ci_cao <- ci.auc(roc_cao_gc)
auc_obj_val <- auc(roc_obj_val); ci_obj_val <- ci.auc(roc_obj_val)

# ROC data
roc_data <- data.frame(
  FPR = c(1 - roc_male_gc$specificities,
          1 - roc_female_gc$specificities,
          1 - roc_Oh_gc$specificities,
          1 - roc_zhu_gc$specificities,
          1 - roc_zhou_gc$specificities,
          1 - roc_cao_gc$specificities,
          1 - roc_obj_val$specificities),
  TPR = c(roc_male_gc$sensitivities,
          roc_female_gc$sensitivities,
          roc_Oh_gc$sensitivities,
          roc_zhu_gc$sensitivities,
          roc_zhou_gc$sensitivities,
          roc_cao_gc$sensitivities,
          roc_obj_val$sensitivities),
  Model = rep(c("Eom (Male)", 
                "Eom (Female)", 
                "Oh", 
                "Zhu", 
                "Zhou", 
                "Cao", 
                "New Model"),
              times = c(length(roc_male_gc$sensitivities),
                        length(roc_female_gc$sensitivities),
                        length(roc_Oh_gc$sensitivities),
                        length(roc_zhu_gc$sensitivities),
                        length(roc_zhou_gc$sensitivities),
                        length(roc_cao_gc$sensitivities),
                        length(roc_obj_val$sensitivities)))
)

# colors
my.cols <- c("#115699", "#F7BD6F", "#CF3D3E", "#95C6DE", "#7BB661", "#C97A40", "#8B5FBF")

# labels
model_labels <- c(
  paste0("Eom (Male): ", sprintf("%.3f", auc_gc), " (", sprintf("%.3f", ci_gc[1]), "-", sprintf("%.3f", ci_gc[3]), ")"),
  paste0("Eom (Female): ", sprintf("%.3f", auc_gc_female), " (", sprintf("%.3f", ci_gc_female[1]), "-", sprintf("%.3f", ci_gc_female[3]), ")"),
  paste0("Oh: ", sprintf("%.3f", auc_oh), " (", sprintf("%.3f", ci_oh[1]), "-", sprintf("%.3f", ci_oh[3]), ")"),
  paste0("Zhu: ", sprintf("%.3f", auc_zhu), " (", sprintf("%.3f", ci_zhu[1]), "-", sprintf("%.3f", ci_zhu[3]), ")"),
  paste0("Zhou: ", sprintf("%.3f", auc_zhou), " (", sprintf("%.3f", ci_zhou[1]), "-", sprintf("%.3f", ci_zhou[3]), ")"),
  paste0("Cao: ", sprintf("%.3f", auc_cao), " (", sprintf("%.3f", ci_cao[1]), "-", sprintf("%.3f", ci_cao[3]), ")"),
  paste0("New Model: ", sprintf("%.3f", auc_obj_val), " (", sprintf("%.3f", ci_obj_val[1]), "-", sprintf("%.3f", ci_obj_val[3]), ")")
)

# factor
roc_data$Model <- factor(
  roc_data$Model,
  levels = c("Eom (Male)", "Eom (Female)", "Oh", "Zhu", "Zhou", "Cao", "New Model"),
  labels = model_labels
)

# plotting
roc_plot <- ggplot(roc_data, aes(x = FPR, y = TPR, color = Model)) +
  geom_line(linewidth = 1) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray") +
  scale_color_manual(values = my.cols) +
  labs(title = "ROC Curves (outcome= Gastric Cancer)",
       x = "1 - Specificity",
       y = "Sensitivity",
       color = "Model: AUC (95% CI)") +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    panel.border = element_rect(color = "black", fill = NA),
    axis.ticks = element_line(color = "black", linewidth = 0.5),
    axis.ticks.length = unit(0.1, "cm"),
    plot.background = element_rect(fill = "white"),
    legend.position = c(0.75, 0.25)
  )

print(roc_plot)

### plotting ROC curves 
### Figure 7b
## GC+HGIN

library(pROC)
library(ggplot2)

# calculating AUC and 95% for validation set, outcome=GC/HGIN
val_QRA$GC_binary_new <- ifelse(val_QRA$outcome   %in% c("GC", "HGIN"), 1, 0)
roc_val_new <- roc(response = val_QRA$GC_binary_new , predictor = val_QRA$riskscore)

auc(roc_val_new)
ci.auc(roc_val_new)

auc_eom_male     <- auc(roc_male_new);     ci_eom_male     <- ci.auc(roc_male_new)
auc_eom_female   <- auc(roc_female_new);   ci_eom_female   <- ci.auc(roc_female_new)
auc_oh           <- auc(roc_Oh_new);       ci_oh           <- ci.auc(roc_Oh_new)
auc_zhu          <- auc(roc_zhu_new);      ci_zhu          <- ci.auc(roc_zhu_new)
auc_zhou         <- auc(roc_zhou_new);     ci_zhou         <- ci.auc(roc_zhou_new)
auc_cao          <- auc(roc_cao_new);      ci_cao          <- ci.auc(roc_cao_new)
auc_val_new      <- auc(roc_val_new);      ci_val_new      <- ci.auc(roc_val_new)

# ROC data
roc_data_new <- data.frame(
  FPR = c(1 - roc_male_new$specificities,
          1 - roc_female_new$specificities,
          1 - roc_Oh_new$specificities,
          1 - roc_zhu_new$specificities,
          1 - roc_zhou_new$specificities,
          1 - roc_cao_new$specificities,
          1 - roc_val_new$specificities),
  
  TPR = c(roc_male_new$sensitivities,
          roc_female_new$sensitivities,
          roc_Oh_new$sensitivities,
          roc_zhu_new$sensitivities,
          roc_zhou_new$sensitivities,
          roc_cao_new$sensitivities,
          roc_val_new$sensitivities),
  
  Model = rep(c("Eom (Male)", 
                "Eom (Female)", 
                "Oh", 
                "Zhu", 
                "Zhou", 
                "Cao", 
                "New Model"),
              times = c(length(roc_male_new$sensitivities),
                        length(roc_female_new$sensitivities),
                        length(roc_Oh_new$sensitivities),
                        length(roc_zhu_new$sensitivities),
                        length(roc_zhou_new$sensitivities),
                        length(roc_cao_new$sensitivities),
                        length(roc_val_new$sensitivities)))
)


#  colors
my.cols <- c("#115699", "#F7BD6F", "#CF3D3E", "#95C6DE", "#7BB661", "#C97A40", "#8B5FBF")

# labels
model_labels <- c(
  paste0("Eom (Male): ", sprintf("%.3f", auc_eom_male), " (", sprintf("%.3f", ci_eom_male[1]), "-", sprintf("%.3f", ci_eom_male[3]), ")"),
  paste0("Eom (Female): ", sprintf("%.3f", auc_eom_female), " (", sprintf("%.3f", ci_eom_female[1]), "-", sprintf("%.3f", ci_eom_female[3]), ")"),
  paste0("Oh: ", sprintf("%.3f", auc_oh), " (", sprintf("%.3f", ci_oh[1]), "-", sprintf("%.3f", ci_oh[3]), ")"),
  paste0("Zhu: ", sprintf("%.3f", auc_zhu), " (", sprintf("%.3f", ci_zhu[1]), "-", sprintf("%.3f", ci_zhu[3]), ")"),
  paste0("Zhou: ", sprintf("%.3f", auc_zhou), " (", sprintf("%.3f", ci_zhou[1]), "-", sprintf("%.3f", ci_zhou[3]), ")"),
  paste0("Cao: ", sprintf("%.3f", auc_cao), " (", sprintf("%.3f", ci_cao[1]), "-", sprintf("%.3f", ci_cao[3]), ")"),
  paste0("New Model: ", sprintf("%.3f", auc_val_new), " (", sprintf("%.3f", ci_val_new[1]), "-", sprintf("%.3f", ci_val_new[3]), ")")
)

# factor
roc_data_new$Model <- factor(
  roc_data_new$Model,
  levels = c("Eom (Male)", "Eom (Female)", "Oh", "Zhu", "Zhou", "Cao", "New Model"),
  labels = model_labels)

# plotting
roc_plot_new <- ggplot(roc_data_new, aes(x = FPR, y = TPR, color = Model)) +
  geom_line(linewidth = 1) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray") +
  scale_color_manual(values = my.cols) +
  labs(title = "ROC Curves (outcome= Gastric Cancer / High-Grade Intraepithelial Neoplasia)",
       x = "1 - Specificity",
       y = "Sensitivity",
       color = "Model: AUC (95% CI)") +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    panel.border = element_rect(color = "black", fill = NA),
    axis.ticks = element_line(color = "black", linewidth = 0.5),
    axis.ticks.length = unit(0.1, "cm"),
    plot.background = element_rect(fill = "white"),
    legend.position = c(0.75, 0.25))

print(roc_plot_new)

### plotting DCA curves 
### Figure 7c
### DCA  outcome=GC

library(rmda)
library(ggplot2)
library(dplyr)

model_list <- list(
  Eom_male = list(data = Eom_male, outcome = "GC_binary", predictor = "riskscore"),
  Eom_female = list(data = Eom_female, outcome = "GC_binary", predictor = "riskscore"),
  Oh = list(data = Oh, outcome = "GC_binary", predictor = "riskscore"),
  zhu = list(data = zhu, outcome = "GC_binary", predictor = "riskscore"),
  zhou = list(data = zhou, outcome = "GC_binary", predictor = "riskscore"),
  cao = list(data = cao, outcome = "GC_binary", predictor = "riskscore"),
  val_QRA = list(data = val_QRA, outcome = "GC_binary", predictor = "riskscore"))

for (model_name in names(model_list)) {
  data <- model_list[[model_name]]$data
  outcome_col <- model_list[[model_name]]$outcome
  data[[outcome_col]] <- as.numeric(as.character(data[[outcome_col]]))
  model_list[[model_name]]$data <- data
}

threshold_range <- seq(0, 0.5, by = 0.01)

get_dca_obj <- function(data, outcome_col, predictor_col, thresholds, study_design = "cohort") {
  formula_str <- as.formula(paste0(outcome_col, " ~ ", predictor_col))
  decision_curve(
    formula_str,
    data = data,
    family = binomial(),
    policy = "opt-in",
    thresholds = thresholds,
    study.design = study_design,
    confidence.intervals = FALSE )}

dca_results <- list()
for (model_name in names(model_list)) {
  d <- model_list[[model_name]]$data
  out_col <- model_list[[model_name]]$outcome
  pred_col <- model_list[[model_name]]$predictor
  
  if (!is.null(d) && all(c(out_col, pred_col) %in% colnames(d))) {
    cat("Calculating DCA for", model_name, "...\n")
    dca_results[[model_name]] <- get_dca_obj(d, out_col, pred_col, threshold_range)
  } else {
    warning("Skipping model ", model_name, " because data or columns are missing")
  }
}

extract_nb <- function(dca_obj, model_name) {
  dca_obj$derived.data %>%
    filter(!model %in% c("All", "None")) %>%
    select(thresholds, NB, model) %>%
    mutate(Model = model_name, type = "Model")
}

dca_data <- bind_rows(
  lapply(names(dca_results), function(nm) extract_nb(dca_results[[nm]], nm))
)

# All/None 
get_reference_curves <- function(data, outcome_col, thresholds) {
  prevalence <- mean(data[[outcome_col]] == 1, na.rm = TRUE)  
  
  ref_df <- data.frame(thresholds = thresholds)
  
  none_df <- ref_df %>%
    mutate(NB = 0,
           Model = "None",
           type = "Reference")
  
  all_df <- ref_df %>%
    mutate(NB = prevalence - (1 - prevalence) * (thresholds / (1 - thresholds)),
           Model = "All",
           type = "Reference")
  
  bind_rows(none_df, all_df)
}

# ref curve
first_model <- model_list[[1]]
ref_data <- get_reference_curves(
  data = first_model$data,
  outcome_col = first_model$outcome,
  thresholds = threshold_range
)

combined_data <- bind_rows(dca_data, ref_data)

# colors and labels
my.cols <- c(
  "Eom_male" = "#115699",
  "Eom_female" = "#F7BD6F",
  "Oh" = "#CF3D3E",
  "zhu" = "#95C6DE",
  "zhou" = "#7BB661",
  "cao" = "#C97A40",
  "val_QRA" = "#8B5FBF",
  "All" = "black",
  "None" = "gray"
)

my.labels <- c(
  "Eom_male" = "Eom(Male)",
  "Eom_female" = "Eom(Female)",
  "Oh" = "Oh",
  "zhu" = "Zhu",
  "zhou" = "Zhou",
  "cao" = "Cao",
  "val_QRA" = "New Model",
  "All" = "All",
  "None" = "None"
)

# plotting
dca_plot <- ggplot() +
  geom_line(
    data = combined_data %>% filter(type == "Model"),
    aes(x = thresholds, y = NB, color = Model),
    linewidth = 1.2,
    linetype = "solid"
  ) +
  geom_line(
    data = combined_data %>% filter(type == "Reference"),
    aes(x = thresholds, y = NB, color = Model),
    linewidth = 1.2,
    linetype = "dashed"
  ) +
  scale_color_manual(
    values = my.cols,
    breaks = names(my.cols),
    labels = my.labels,
    name = NULL
  ) +
  scale_x_continuous(
    breaks = seq(0, 0.15, 0.05),
    limits = c(0, 0.15),
    labels = scales::percent_format(accuracy = 1)
  ) +
  scale_y_continuous(
    breaks = seq(0, 0.015, 0.005),
    limits = c(0, 0.015)
  ) +
  labs(
    title = "Decision Curve Analysis (outcome= Gastric Cancer)",
    x = "Threshold Probability",
    y = "Net Benefit"
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    panel.border = element_rect(color = "black", fill = NA),
    plot.title = element_text(hjust = 0, face = "plain", size = 14),
    legend.position.inside = c(0.8, 0.8),
    legend.key = element_blank(),
    legend.text = element_text(size = 10),
    axis.ticks = element_line(color = "black"),
    axis.line = element_line(color = "black"),
    plot.background = element_rect(fill = "white")
  )

print(dca_plot)

### plotting DCA curves 
### Figure 7d
### DCA  outcome=GC/HGIN

library(rmda)
library(ggplot2)
library(dplyr)

model_list <- list(
  Eom_male = list(data = Eom_male, outcome = "GC_binary_new", predictor = "riskscore"),
  Eom_female = list(data = Eom_female, outcome = "GC_binary_new", predictor = "riskscore"),
  Oh = list(data = Oh, outcome = "GC_binary_new", predictor = "riskscore"),
  zhu = list(data = zhu, outcome = "GC_binary_new", predictor = "riskscore"),
  zhou = list(data = zhou, outcome = "GC_binary_new", predictor = "riskscore"),
  cao = list(data = cao, outcome = "GC_binary_new", predictor = "riskscore"),
  val_QRA = list(data = val_QRA, outcome = "GC_binary_new", predictor = "riskscore"))

for (model_name in names(model_list)) {
  data <- model_list[[model_name]]$data
  outcome_col <- model_list[[model_name]]$outcome
  data[[outcome_col]] <- as.numeric(as.character(data[[outcome_col]]))
  model_list[[model_name]]$data <- data
}

threshold_range <- seq(0, 0.5, by = 0.01)

get_dca_obj <- function(data, outcome_col, predictor_col, thresholds, study_design = "cohort") {
  formula_str <- as.formula(paste0(outcome_col, " ~ ", predictor_col))
  decision_curve(
    formula_str,
    data = data,
    family = binomial(),
    policy = "opt-in",
    thresholds = thresholds,
    study.design = study_design,
    confidence.intervals = FALSE
  )
}

dca_results <- list()
for (model_name in names(model_list)) {
  d <- model_list[[model_name]]$data
  out_col <- model_list[[model_name]]$outcome
  pred_col <- model_list[[model_name]]$predictor
  
  if (!is.null(d) && all(c(out_col, pred_col) %in% colnames(d))) {
    cat("Calculating DCA for", model_name, "...\n")
    dca_results[[model_name]] <- get_dca_obj(d, out_col, pred_col, threshold_range)
  } else {
    warning("Skipping model ", model_name, " because data or columns are missing")
  }
}

extract_nb <- function(dca_obj, model_name) {
  dca_obj$derived.data %>%
    filter(!model %in% c("All", "None")) %>%
    select(thresholds, NB, model) %>%
    mutate(Model = model_name, type = "Model")
}

dca_data <- bind_rows(
  lapply(names(dca_results), function(nm) extract_nb(dca_results[[nm]], nm))
)

# All/None
get_reference_curves <- function(data, outcome_col, thresholds) {
  prevalence <- mean(data[[outcome_col]] == 1, na.rm = TRUE)  
  
  ref_df <- data.frame(thresholds = thresholds)
  
  none_df <- ref_df %>%
    mutate(NB = 0,
           Model = "None",
           type = "Reference")
  
  all_df <- ref_df %>%
    mutate(NB = prevalence - (1 - prevalence) * (thresholds / (1 - thresholds)),
           Model = "All",
           type = "Reference")
  
  bind_rows(none_df, all_df)
}

# ref curve
first_model <- model_list[[1]]
ref_data <- get_reference_curves(
  data = first_model$data,
  outcome_col = first_model$outcome,
  thresholds = threshold_range
)

combined_data <- bind_rows(dca_data, ref_data)

# colors and labels
my.cols <- c(
  "Eom_male" = "#115699",
  "Eom_female" = "#F7BD6F",
  "Oh" = "#CF3D3E",
  "zhu" = "#95C6DE",
  "zhou" = "#7BB661",
  "cao" = "#C97A40",
  "val_QRA" = "#8B5FBF",
  "All" = "black",
  "None" = "gray"
)

my.labels <- c(
  "Eom_male" = "Eom(Male)",
  "Eom_female" = "Eom(Female)",
  "Oh" = "Oh",
  "zhu" = "Zhu",
  "zhou" = "Zhou",
  "cao" = "Cao",
  "val_QRA" = "New Model",
  "All" = "All",
  "None" = "None"
)

# plotting
dca_plot_new <- ggplot() +
  geom_line(
    data = combined_data %>% filter(type == "Model"),
    aes(x = thresholds, y = NB, color = Model),
    linewidth = 1.2,
    linetype = "solid"
  ) +
  geom_line(
    data = combined_data %>% filter(type == "Reference"),
    aes(x = thresholds, y = NB, color = Model),
    linewidth = 1.2,
    linetype = "dashed"
  ) +
  scale_color_manual(
    values = my.cols,
    breaks = names(my.cols),
    labels = my.labels,
    name = NULL
  ) +
  scale_x_continuous(
    breaks = seq(0, 0.15, 0.05),
    limits = c(0, 0.15),
    labels = scales::percent_format(accuracy = 1)
  ) +
  scale_y_continuous( breaks = seq(0, 0.02, 0.005), limits = c(0, 0.02) 
  )+
  labs(
    title = "Decision Curve Analysis (outcome= Gastric Cancer / High-Grade Intraepithelial Neoplasia)",
    x = "Threshold Probability",
    y = "Net Benefit"
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    panel.border = element_rect(color = "black", fill = NA),
    plot.title = element_text(hjust = 0, face = "plain", size = 14),
    legend.position.inside = c(0.8, 0.8),
    legend.key = element_blank(),
    legend.text = element_text(size = 10),
    axis.ticks = element_line(color = "black"),
    axis.line = element_line(color = "black"),
    plot.background = element_rect(fill = "white")
  )

print(dca_plot_new)

### Bootstrap:Compare whether the difference in AUCs between the new model and other models is significant.

library(pROC)
library(foreach)
library(doParallel)

n_cores <- max(1, detectCores() - 1)
cl <- makeCluster(n_cores)
registerDoParallel(cl)

roc_obj_val   <- roc(val_QRA$GC_binary,     val_QRA$riskscore,    quiet = TRUE)
roc_male_gc   <- roc(Eom_male$GC_binary,    Eom_male$riskscore,   quiet = TRUE)
roc_female_gc <- roc(Eom_female$GC_binary,  Eom_female$riskscore, quiet = TRUE)
roc_Oh_gc     <- roc(Oh$GC_binary,          Oh$riskscore,         quiet = TRUE)
roc_zhu_gc    <- roc(zhu$GC_binary,         zhu$riskscore,        quiet = TRUE)
roc_zhou_gc   <- roc(zhou$GC_binary,        zhou$riskscore,       quiet = TRUE)
roc_cao_gc    <- roc(cao$GC_binary,         cao$riskscore,        quiet = TRUE)

compare_list <- list(
  male   = roc_male_gc,
  female = roc_female_gc,
  Oh     = roc_Oh_gc,
  zhu    = roc_zhu_gc,
  zhou   = roc_zhou_gc,
  cao    = roc_cao_gc)

# Bootstrap
bootstrap_auc_test_parallel <- function(roc1, roc2, boot.n = 500) {
  r1 <- roc1$response; p1 <- roc1$predictor; n1 <- length(r1)
  r2 <- roc2$response; p2 <- roc2$predictor; n2 <- length(r2)
  
  obs_diff <- as.numeric(auc(roc1)) - as.numeric(auc(roc2))
  
  boot_diffs <- foreach(b = 1:boot.n,
                        .combine       = c,
                        .packages      = "pROC",
                        .errorhandling = "remove") %dopar% {
                          set.seed(b)
                          idx1 <- sample(n1, replace = TRUE)
                          idx2 <- sample(n2, replace = TRUE)
                          a1 <- as.numeric(auc(roc(r1[idx1], p1[idx1], quiet = TRUE)))
                          a2 <- as.numeric(auc(roc(r2[idx2], p2[idx2], quiet = TRUE)))
                          a1 - a2
                        }
  
  p_val <- 2 * min(mean(boot_diffs >= 0), mean(boot_diffs <= 0))
  p_val <- max(p_val, 1 / boot.n)
  z_val <- obs_diff / sd(boot_diffs)
  
  list(obs_diff = obs_diff, z = z_val, p_value = p_val)}

result_rows <- list()
for (nm in names(compare_list)) {
  cat(sprintf("  obj vs %s ...\n", nm))
  res <- bootstrap_auc_test_parallel(roc_obj_val, compare_list[[nm]], boot.n = 500)
  result_rows[[nm]] <- data.frame(
    Comparison  = paste0("obj vs ", nm),
    AUC_obj     = round(as.numeric(auc(roc_obj_val)), 4),
    AUC_other   = round(as.numeric(auc(compare_list[[nm]])), 4),
    AUC_diff    = round(res$obs_diff, 4),
    Z           = round(res$z, 4),
    P_value     = round(res$p_value, 4),
    Sig         = ifelse(res$p_value < 0.001, "***",
                         ifelse(res$p_value < 0.01,  "**",
                                ifelse(res$p_value < 0.05,  "*", "ns")))
  )}

result_df <- do.call(rbind, result_rows)
rownames(result_df) <- NULL

stopCluster(cl)
registerDoSEQ()

cat("\n==========comparison results ==========\n")
print(result_df, row.names = FALSE)

### Figure 3

library(ggplot2)
library(ggsci)

# Define plotting function
plot_density <- function(data, title_prefix, save_name) {
  
  data$colour <- ifelse(data$GC_binary == 1, "#AD002A99", "#00468B99")
  
  p <- ggplot() +
    geom_density(
      data = data,
      aes(x = riskscore,
          group = GC_binary,
          fill = colour),
      alpha = 0.35,
      adjust = 4
    ) +
    xlab("Risk Score") +
    ylab("Frequency Density") +
    scale_fill_lancet(labels = c("GC-free", "GC")) +
    theme_bw() +
    theme(
      panel.border = element_blank(),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      axis.line = element_line(colour = "black"),
      
      axis.title.x = element_text(
        face = "plain",
        color = "black",
        size = 12,
        vjust = -1.2
      ),
      
      axis.title.y = element_text(
        face = "plain",
        color = "black",
        size = 12
      ),
      
      axis.text.x = element_text(
        face = "plain",
        color = "black",
        size = 12
      ),
      
      axis.text.y = element_text(
        face = "plain",
        color = "black",
        size = 12
      ),
      
      legend.position = c(0.85, 0.85),
      legend.title = element_blank(),
      legend.text = element_text(size = 18)
    )
  
  ggsave(
    filename = file.path(
      Sys.getenv("USERPROFILE"),
      "Desktop",
      paste0(save_name, "_F3.svg")
    ),
    plot = p,
    width = 6,
    height = 6,
    device = "svg"
  )
  
  return(p)
}

# Run all datasets
datasets <- list(
  zhu = zhu,
  zhou = zhou,
  cao = cao,
  val_QRA = val_QRA,
  Eom_male = Eom_male,
  Eom_female = Eom_female,
  Oh = Oh
)

plots <- mapply(
  plot_density,
  data = datasets,
  title_prefix = names(datasets),
  save_name = names(datasets),
  SIMPLIFY = FALSE
)

# View plots
plots$zhu
plots$zhou
plots$cao
plots$val_QRA
plots$Eom_male
plots$Eom_female
plots$Oh

### risk stratification: 6 external models
##  table 3

library(dplyr)
library(flextable)
library(officer)

# risk stratification function
risk_table <- function(data, model_name,
                       columns_of_interest = c("GC", "HGIN", "LGIN", "GPC", "inflammation/normal", "others"),
                       desktop_path = file.path(Sys.getenv("USERPROFILE"), "Desktop")) {
  
  data$score_raw <- data$riskscore
  
  if (model_name == "Oh") {
    
    # rank-based quartile
    r <- rank(data$riskscore, ties.method = "first")
    
    q_breaks <- quantile(r, probs = c(0, 0.25, 0.5, 0.75, 1), na.rm = TRUE)
    
    data$group <- cut(
      r,
      breaks = q_breaks,
      labels = c("Q1", "Q2", "Q3", "Q4"),
      include.lowest = TRUE
    )
    
  } else {
    
    # standard quantile cut
    q_breaks <- quantile(data$riskscore,
                         probs = c(0, 0.25, 0.5, 0.75, 1),
                         na.rm = TRUE)
    
    data$group <- cut(
      data$riskscore,
      breaks = q_breaks,
      labels = c("Q1", "Q2", "Q3", "Q4"),
      include.lowest = TRUE,
      right = TRUE
    )
  }
  
  # frequency table
  tab <- table(data$group, data$outcome)
  
  df_n <- as.data.frame.matrix(tab)
  df_n$group <- rownames(df_n)
  
  df_pct <- as.data.frame.matrix(prop.table(tab, 1) * 100)
  df_pct$group <- rownames(df_pct)
  
  df_n$total <- rowSums(df_n[, setdiff(colnames(df_n), "group")])
  
  # score range
  range_df <- data %>%
    group_by(group) %>%
    summarise(
      score_range = paste0(
        round(min(score_raw, na.rm = TRUE), 4),
        " – ",
        round(max(score_raw, na.rm = TRUE), 4)
      ),
      .groups = "drop"
    )
  
  for (col in columns_of_interest) {
    if (!col %in% colnames(df_n)) df_n[[col]] <- 0
    if (!col %in% colnames(df_pct)) df_pct[[col]] <- 0
  }
  
  # merge output
  output <- df_n %>%
    left_join(df_pct, by = "group", suffix = c(".n", ".pct")) %>%
    left_join(range_df, by = "group") %>%
    select(
      group,
      score_range,
      total,
      all_of(paste0(columns_of_interest, ".n")),
      all_of(paste0(columns_of_interest, ".pct"))
    )
  
  # export Word
  doc <- read_docx() %>%
    body_add_flextable(autofit(flextable(output)))
  
  print(
    doc,
    target = file.path(
      desktop_path,
      paste0(model_name, "_risk_stratification.docx")
    )
  )
  
  message(model_name, " saved")
  
  return(output)
}

# batch run 
models <- list(
  Eom_male,
  Eom_female,
  Oh,
  zhu,
  zhou,
  cao
)

model_names <- c(
  "Eom_male",
  "Eom_female",
  "Oh",
  "zhu",
  "zhou",
  "cao"
)

results <- mapply(
  risk_table,
  data = models,
  model_name = model_names,
  SIMPLIFY = FALSE
)

### Fill the "group" column generated by the above code back into each model's dataset
library(dplyr)

# clean risk grouping function
add_risk_group <- function(data, model_name) {
  
  if (model_name == "Oh") {
    
    r <- rank(data$riskscore, ties.method = "first")
    
    q_breaks <- quantile(r,
                         probs = c(0, 0.25, 0.5, 0.75, 1),
                         na.rm = TRUE)
    
    data$group <- cut(
      r,
      breaks = q_breaks,
      labels = c("Q1", "Q2", "Q3", "Q4"),
      include.lowest = TRUE
    )
    
  } else {
    
    q_breaks <- quantile(data$riskscore,
                         probs = c(0, 0.25, 0.5, 0.75, 1),
                         na.rm = TRUE)
    
    data$group <- cut(
      data$riskscore,
      breaks = q_breaks,
      labels = c("Q1", "Q2", "Q3", "Q4"),
      include.lowest = TRUE,
      right = TRUE
    )
  }
  
  return(data)
}

models <- list(
  Eom_male = Eom_male,
  Eom_female = Eom_female,
  Oh = Oh,
  zhu = zhu,
  zhou = zhou,
  cao = cao
)

models_with_group <- mapply(
  add_risk_group,
  data = models,
  model_name = names(models),
  SIMPLIFY = FALSE
)

Eom_male   <- models_with_group$Eom_male
Eom_female <- models_with_group$Eom_female
Oh         <- models_with_group$Oh
zhu        <- models_with_group$zhu
zhou       <- models_with_group$zhou
cao        <- models_with_group$cao

### Figure 4

library(ggplot2)
library(scales)
library(svglite)

# Custom colors
my.cols <- c(
  "GC"                     = "#CF3D3E",
  "GPL"                    = "#F7BD6F",
  "GPC"                    = "#115699",
  "inflammation/normal"    = "#0E6DB3",
  "others"                 = "#5CAAD7"
)

# Plotting
plot_stacked <- function(data,
                         model_name,
                         desktop_path = file.path(Sys.getenv("USERPROFILE"), "Desktop")) {
  
  data$group <- factor(
    data$group,
    levels = c("Q1", "Q2", "Q3", "Q4")
  )
  
  data$outcome_1 <- factor(
    data$outcome_1,
    levels = names(my.cols)
  )
  
  p <- ggplot(data, aes(x = group, fill = outcome_1)) +
    
    geom_bar(
      position = "fill",
      width = 0.5
    ) +
    
    scale_fill_manual(
      values = my.cols,
      labels = c(
        "Gastric cancer",
        "Gastric precancerous lesions",
        "Gastric precancerous conditions",
        "Inflammation/Normal",
        "Others"
      )
    ) +
    
    scale_y_continuous(labels = percent) +
    
    labs(
      x = "Risk category",
      y = "Proportion",
      fill = ""
    ) +
    
    guides(
      fill = guide_legend(
        ncol = 1,
        override.aes = list(size = 5)
      )
    ) +
    
    theme_bw() +
    
    theme(
      panel.grid = element_blank(),
      
      axis.title.x = element_text(
        face = "plain",
        color = "black",
        size = 12,
        vjust = -1.2
      ),
      
      axis.title.y = element_text(
        face = "plain",
        color = "black",
        size = 12
      ),
      
      axis.text.x = element_text(
        face = "plain",
        color = "black",
        size = 12
      ),
      
      axis.text.y = element_text(
        face = "plain",
        color = "black",
        size = 12
      ),
      
      legend.position = "right",
      
      legend.key.height = unit(0.6, "cm"),
      
      legend.text = element_text(
        face = "plain",
        color = "black",
        size = 12
      )
    )
  
  ggsave(
    filename = file.path(
      desktop_path,
      paste0(model_name, "_F4.svg")
    ),
    plot = p,
    width = 6,
    height = 6,
    units = "in",
    dpi = 300,
    device = svglite::svglite
  )
  
  message(model_name, " saved")
  
  return(p)
}

# Run all datasets
plots <- mapply(
  plot_stacked,
  
  data = list(
    zhu,
    zhou,
    cao,
    val_QRA,
    Eom_male,
    Eom_female,
    Oh
  ),
  
  model_name = c(
    "zhu",
    "zhou",
    "cao",
    "val_QRA",
    "Eom_male",
    "Eom_female",
    "Oh"
  ),
  
  SIMPLIFY = FALSE
)

# View plots
plots$zhu
plots$zhou
plots$cao
plots$val_QRA
plots$Eom_male
plots$Eom_female
plots$Oh

### Figure 5

library(dplyr)
library(ggplot2)
library(svglite)
library(scales)

# color palette
my.cols <- c(
  "GC"   = "#CF3D3E",
  "GPL" = "#F7BD6F",
  "GPC" = "#115699",
  "inflammation/normal"   = "#0E6DB3",
  "others"   = "#5CAAD7"
)

desktop_path <- file.path(Sys.getenv("USERPROFILE"), "Desktop")

# plotting 
plot_cumulative <- function(data, model_name, desktop_path) {
  
  data$group <- factor(data$group, levels = c("Q4","Q3","Q2","Q1"))
  data$outcome_1 <- factor(data$outcome_1, levels = names(my.cols))
  
  cumulative_data <- data %>%
    group_by(outcome_1, group) %>%
    summarise(count = n(), .groups = "drop") %>%
    arrange(outcome_1, group) %>%
    group_by(outcome_1) %>%
    mutate(
      cum_count = cumsum(count),
      cum_perc  = cum_count / sum(count)
    ) %>%
    ungroup()
  
  p <- ggplot(
    cumulative_data,
    aes(x = group, y = cum_perc, color = outcome_1, group = outcome_1)
  ) +
    geom_line(linewidth = 1.2) +
    
    scale_color_manual(
      values = my.cols,
      labels = c(
        "Gastric cancer",
        "Gastric precancerous lesions",
        "Gastric precancerous conditions",
        "Inflammation/Normal",
        "Others"
      )
    ) +
    
    scale_x_discrete(labels = c("Q4","Q3","Q2","Q1")) +
    scale_y_continuous(labels = percent_format()) +
    
    labs(
      x = "Risk category",
      y = "Cumulative Proportion",
      color = ""
    ) +
    
    guides(
      color = guide_legend(
        ncol = 1,
        override.aes = list(size = 5)
      )
    ) +
    
    theme_bw() +
    theme(
      panel.grid        = element_blank(),
      axis.title.x      = element_text(face = "plain", color = "black", size = 12, vjust = -1.2),
      axis.title.y      = element_text(face = "plain", color = "black", size = 12),
      axis.text.x       = element_text(face = "plain", color = "black", size = 12),
      axis.text.y       = element_text(face = "plain", color = "black", size = 12),
      legend.position   = "right",
      legend.key.height = unit(0.6, "cm"),
      legend.text       = element_text(face = "plain", color = "black", size = 12)
    )
  
  ggsave(
    filename = file.path(desktop_path, paste0(model_name, "_F5.svg")),
    plot = p,
    width = 8,
    height = 6,
    units = "in",
    dpi = 300,
    device = svglite::svglite
  )
  
  message(model_name, "saved")
  
  return(p)
}

models <- list(
  zhu       = zhu,
  zhou      = zhou,
  cao       = cao,
  val_QRA   = val_QRA,
  Eom_male  = Eom_male,
  Eom_female= Eom_female,
  Oh        = Oh
)

plots <- mapply(
  plot_cumulative,
  data = models,
  model_name = names(models),
  MoreArgs = list(desktop_path = desktop_path),
  SIMPLIFY = FALSE
)

### PPV NPV
## table 4

library(dplyr)
library(flextable)
library(officer)

# function: PPV / NPV table
calc_ppv_npv <- function(data, model_name,
                         desktop_path = file.path(Sys.getenv("USERPROFILE"), "Desktop")) {
  
  # Table 1: GC 
  t1 <- data %>%
    group_by(group) %>%
    summarise(
      group_total = n(),
      gc_cases    = sum(outcome == "GC", na.rm = TRUE),
      non_gc      = sum(outcome != "GC", na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      PPV = round(gc_cases / group_total, 4),
      NPV = round(non_gc   / group_total, 4)
    )
  
  # Table 2: GC + HGD
  t2 <- data %>%
    group_by(group) %>%
    summarise(
      group_total    = n(),
      positive_cases = sum(GC_binary_new == 1, na.rm = TRUE),
      negative_cases = sum(GC_binary_new == 0, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      PPV = round(positive_cases / group_total, 4),
      NPV = round(negative_cases / group_total, 4)
    )
  
  save_docx <- function(df, suffix) {
    doc <- read_docx() %>%
      body_add_flextable(autofit(flextable(df)))
    
    print(
      doc,
      target = file.path(desktop_path,
                         paste0(model_name, suffix))
    )
  }
  
  save_docx(t1, "_PPV_NPV_GC.docx")
  save_docx(t2, "_PPV_NPV_GC_HGD.docx")
  
  message(model_name, " saved")
  
  return(list(GC = t1, GC_HGD = t2))
}

models <- list(
  zhu        = zhu,
  zhou       = zhou,
  cao        = cao,
  val_QRA    = val_QRA,
  Eom_male   = Eom_male,
  Eom_female = Eom_female,
  Oh         = Oh
)

results <- mapply(
  calc_ppv_npv,
  data = models,
  model_name = names(models),
  SIMPLIFY = FALSE)

### OR

library(dplyr)
library(broom)
library(flextable)
library(officer)

# function: OR analysis
calc_or <- function(data, model_name,
                    desktop_path = file.path(Sys.getenv("USERPROFILE"), "Desktop")) {
  
  data$group <- factor(
    data$group,
    levels = c("Q1", "Q2", "Q3", "Q4")
  )
  
  get_or <- function(outcome_var) {
    
    glm(
      as.formula(paste(outcome_var, "~ group")),
      data = data,
      family = binomial()
    ) %>%
      tidy(exponentiate = TRUE, conf.int = TRUE) %>%
      
      filter(term != "(Intercept)") %>%
      
      rename(
        `Risk group` = term,
        OR = estimate,
        `95% CI low` = conf.low,
        `95% CI high` = conf.high,
        `P value` = p.value
      ) %>%
      
      mutate(
        OR = round(OR, 2),
        `95% CI low` = round(`95% CI low`, 2),
        `95% CI high` = round(`95% CI high`, 2),
        `P value` = format(`P value`,
                           digits = 2,
                           scientific = TRUE)
      )
  }
  
  t1 <- get_or("GC_binary")
  t2 <- get_or("GC_binary_new")
  
  save_docx <- function(df, suffix) {
    
    doc <- read_docx() %>%
      body_add_flextable(
        autofit(flextable(df))
      )
    
    print(
      doc,
      target = file.path(
        desktop_path,
        paste0(model_name, suffix)
      )
    )
  }
  
  save_docx(t1, "_GC_OR.docx")
  save_docx(t2, "_GC_HGD_OR.docx")
  
  message(model_name, " saved")
  
  return(list(
    GC = t1,
    GC_HGD = t2
  ))
}

models <- list(
  zhu        = zhu,
  zhou       = zhou,
  cao        = cao,
  val_QRA    = val_QRA,
  Eom_male   = Eom_male,
  Eom_female = Eom_female,
  Oh         = Oh
)

results <- mapply(
  calc_or,
  data = models,
  model_name = names(models),
  SIMPLIFY = FALSE)

### OR GC forest plot
## Figure 6

library(grid)
library(forestploter)
library(svglite)

desktop <- file.path(Sys.getenv("USERPROFILE"), "Desktop")

# read data
dt <- read.csv(file.path(desktop, "OR-GC.csv"), sep = ",", header = TRUE)
dt$se <- (log(dt$high) - log(dt$OR)) / 1.96
dt$` ` <- paste(rep(" ", 30), collapse = " ")
dt$`OR (95%CI)` <- ifelse(
  is.na(dt$se), "",
  sprintf("%.2f (%.2f–%.2f)", dt$OR, dt$low, dt$high)
)

dt$P <- ifelse(is.na(dt$OR), "",
               sprintf("%.2e", dt[[5]]))
header_rows <- c(1, 5, 9, 13, 17, 21, 25)
dt$P[header_rows] <- ""

mytheme <- forest_theme(
  base_size = 12, base_family = "Times New Roman",
  ci_pch = 15, ci_col = "#084594", ci_fill = "#2171B5",
  ci_alpha = 0.85, ci_lty = 1, ci_lwd = 1.5, ci_Theight = 0.2,
  refline_gp = gpar(lwd = 1.2, lty = "dashed", col = "#6BAED6"),
  xaxis_gp   = gpar(fontsize = 10, fontfamily = "Times New Roman", cex = 1),
  title_just = "left",
  title_gp   = gpar(cex = 1.1, fontface = "bold", col = "#08306B",
                    fontfamily = "Times New Roman")
)

# plotting
P <- forest(
  dt[, c(1, 7, 8, 5)],          # Models | empty | OR(95%CI) | P
  est       = dt$OR,
  lower     = dt$low,
  upper     = dt$high,
  sizes     = rep(0.5, nrow(dt)),
  ci_column = 2,
  ref_line  = 1,
  x_trans   = "log",
  xlim      = c(0.1, 20),
  ticks_at  = c(0.1, 0.5, 1, 2, 5, 10, 20),
  theme     = mytheme
)

P <- edit_plot(P, row = seq_len(nrow(dt)), which = "background",
               gp = gpar(fill = "white"))
P <- edit_plot(P, row = header_rows, which = "background",
               gp = gpar(fill = "#C6DBEF"))
P <- edit_plot(P, row = header_rows, which = "text",
               gp = gpar(fontface = "bold", col = "#08306B",
                         fontfamily = "Times New Roman"))

grid.newpage(); grid.draw(P)

# save
svglite::svglite(file.path(desktop, "OR-GC.svg"), width = 10, height = 12)
grid.draw(P)
dev.off()

### OR GC+HGIN forest plot
## Figure 6

library(grid)
library(forestploter)
library(svglite)

desktop <- file.path(Sys.getenv("USERPROFILE"), "Desktop")

# read data
dt <- read.csv(file.path(desktop, "OR-GC+HGD.csv"), sep = ",", header = TRUE)
dt$se <- (log(dt$high) - log(dt$OR)) / 1.96
dt$` ` <- paste(rep(" ", 30), collapse = " ")
dt$`OR (95%CI)` <- ifelse(
  is.na(dt$se), "",
  sprintf("%.2f (%.2f–%.2f)", dt$OR, dt$low, dt$high)
)

dt$P <- ifelse(is.na(dt$OR), "",
               sprintf("%.2e", dt[[5]]))
header_rows <- c(1, 5, 9, 13, 17, 21, 25)
dt$P[header_rows] <- ""

mytheme <- forest_theme(
  base_size = 12, base_family = "Times New Roman",
  ci_pch = 15, ci_col = "#084594", ci_fill = "#2171B5",
  ci_alpha = 0.85, ci_lty = 1, ci_lwd = 1.5, ci_Theight = 0.2,
  refline_gp = gpar(lwd = 1.2, lty = "dashed", col = "#6BAED6"),
  xaxis_gp   = gpar(fontsize = 10, fontfamily = "Times New Roman", cex = 1),
  title_just = "left",
  title_gp   = gpar(cex = 1.1, fontface = "bold", col = "#08306B",
                    fontfamily = "Times New Roman")
)

# plotting
P <- forest(
  dt[, c(1, 7, 8, 5)],          # Models | empty | OR(95%CI) | P
  est       = dt$OR,
  lower     = dt$low,
  upper     = dt$high,
  sizes     = rep(0.5, nrow(dt)),
  ci_column = 2,
  ref_line  = 1,
  x_trans   = "log",
  xlim      = c(0.1, 20),
  ticks_at  = c(0.1, 0.5, 1, 2, 5, 10, 20),
  theme     = mytheme
)

P <- edit_plot(P, row = seq_len(nrow(dt)), which = "background",
               gp = gpar(fill = "white"))
P <- edit_plot(P, row = header_rows, which = "background",
               gp = gpar(fill = "#C6DBEF"))
P <- edit_plot(P, row = header_rows, which = "text",
               gp = gpar(fontface = "bold", col = "#08306B",
                         fontfamily = "Times New Roman"))

grid.newpage()
grid.draw(P)

# save
svglite::svglite(file.path(desktop, "OR-GC+HGD.svg"), width = 10, height = 12)
grid.draw(P)
dev.off()
head(train_QRA$riskscore)