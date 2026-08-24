# ============================================================
# DATA 230 Final Project 
# Author: Alfayed Valme
# Dataset: Heart Failure Clinical Records
# ============================================================


# ------------------------------------------------------------
# 1. Install and load packages
# ------------------------------------------------------------

# Run this section once if the packages are not already installed
required_packages <- c(
  "tidyverse",
  "janitor",
  "caret",
  "pROC",
  "car"
)

packages_to_install <- required_packages[
  !required_packages %in% installed.packages()[, "Package"]
]

if (length(packages_to_install) > 0) {
  install.packages(packages_to_install)
}

library(tidyverse)
library(janitor)
library(caret)
library(pROC)
library(car)


# ------------------------------------------------------------
# 2. Load the dataset
# ------------------------------------------------------------

data_url <- paste0(
  "https://archive.ics.uci.edu/static/public/519/",
  "heart+failure+clinical+records.zip"
)
download_path <- tempfile(fileext = ".zip")
extract_path <- tempfile(pattern = "heart_failure_data_")
dir.create(extract_path)
download.file(data_url, download_path, mode = "wb", quiet = TRUE)
unzip(download_path, exdir = extract_path)

data_path <- list.files(
  extract_path,
  pattern = "heart_failure_clinical_records_dataset\\.csv$",
  recursive = TRUE,
  full.names = TRUE
)[1]

if (is.na(data_path)) {
  stop("The expected CSV was not found in the UCI download.")
}

df <- readr::read_csv(data_path, show_col_types = FALSE) |>
  mutate(patient_id = row_number()) |>
  select(patient_id, everything())

# Print the first few rows
head(df)

# Inspect the original data structure
glimpse(df)


# ------------------------------------------------------------
# 3. Check the data before cleaning
# ------------------------------------------------------------

# Number of rows and columns
dim(df)

# Column names
names(df)

# Count missing values in each column
colSums(is.na(df))

# Summary statistics
summary(df)


# ------------------------------------------------------------
# 4. Clean the data
# ------------------------------------------------------------

df_clean <- df |>
  janitor::clean_names() |>
  
  # Rename longer or unclear variables
  rename(
    cpk = creatinine_phosphokinase,
    follow_up_days = time
  ) |>
  
  # Fix variable types
  mutate(
    patient_id = as.character(patient_id),
    
    anaemia = factor(
      anaemia,
      levels = c(0, 1),
      labels = c("No", "Yes")
    ),
    
    diabetes = factor(
      diabetes,
      levels = c(0, 1),
      labels = c("No", "Yes")
    ),
    
    high_blood_pressure = factor(
      high_blood_pressure,
      levels = c(0, 1),
      labels = c("No", "Yes")
    ),
    
    sex = factor(
      sex,
      levels = c(0, 1),
      labels = c("Female", "Male")
    ),
    
    smoking = factor(
      smoking,
      levels = c(0, 1),
      labels = c("No", "Yes")
    ),
    
    death_event = factor(
      death_event,
      levels = c(0, 1),
      labels = c("Survived", "Died")
    )
  ) |>
  
  # Remove incomplete rows if any exist
  drop_na()


# Inspect cleaned data
glimpse(df_clean)

# Confirm missing values after cleaning
colSums(is.na(df_clean))

# Confirm number of observations after cleaning
dim(df_clean)


# ------------------------------------------------------------
# 5. Create new features
# ------------------------------------------------------------

df_clean <- df_clean |>
  mutate(
    
    # Feature 1: age category
    age_group = case_when(
      age < 50 ~ "Under 50",
      age < 65 ~ "50-64",
      age >= 65 ~ "65+"
    ),
    
    # Feature 2: reduced ejection fraction indicator
    reduced_ef = case_when(
      ejection_fraction < 40 ~ "Reduced EF",
      ejection_fraction >= 40 ~ "Not Reduced EF"
    ),
    
    # Convert the new categories to factors
    age_group = factor(
      age_group,
      levels = c("Under 50", "50-64", "65+")
    ),
    
    reduced_ef = factor(
      reduced_ef,
      levels = c("Not Reduced EF", "Reduced EF")
    )
  )


# Preview the newly created features
df_clean |>
  select(
    patient_id,
    age,
    age_group,
    ejection_fraction,
    reduced_ef,
    death_event
  ) |>
  head()


# Display counts for the new features
table(df_clean$age_group)
table(df_clean$reduced_ef)


# ------------------------------------------------------------
# 6. Create and print the data dictionary
# ------------------------------------------------------------

data_dictionary <- tibble(
  variable = c(
    "patient_id",
    "age",
    "anaemia",
    "cpk",
    "diabetes",
    "ejection_fraction",
    "high_blood_pressure",
    "platelets",
    "serum_creatinine",
    "serum_sodium",
    "sex",
    "smoking",
    "follow_up_days",
    "death_event",
    "age_group",
    "reduced_ef"
  ),
  
  meaning = c(
    "Unique patient identification number",
    "Age of the patient",
    "Whether the patient had anaemia",
    "Level of creatinine phosphokinase enzyme in the blood",
    "Whether the patient had diabetes",
    "Percentage of blood leaving the heart during each contraction",
    "Whether the patient had high blood pressure",
    "Platelet count in the blood",
    "Level of creatinine in the blood",
    "Level of sodium in the blood",
    "Recorded biological sex",
    "Whether the patient smoked",
    "Length of the patient follow-up period",
    "Whether the patient died during the follow-up period",
    "Age category created from the patient's age",
    "Whether the patient's ejection fraction was below 40 percent"
  ),
  
  type = c(
    "Character",
    "Numeric",
    "Factor",
    "Numeric",
    "Factor",
    "Numeric",
    "Factor",
    "Numeric",
    "Numeric",
    "Numeric",
    "Factor",
    "Factor",
    "Numeric",
    "Factor",
    "Factor",
    "Factor"
  ),
  
  units = c(
    "ID",
    "Years",
    "Yes/No",
    "mcg/L",
    "Yes/No",
    "Percent",
    "Yes/No",
    "Kiloplatelets/mL",
    "mg/dL",
    "mEq/L",
    "Female/Male",
    "Yes/No",
    "Days",
    "Survived/Died",
    "Age category",
    "Reduced/Not reduced"
  )
)

print(data_dictionary)

# Save the data dictionary as a CSV file
write_csv(
  data_dictionary,
  "heart_failure_data_dictionary.csv"
)


# ------------------------------------------------------------
# 7. Create a folder for saved figures
# ------------------------------------------------------------

dir.create(
  "figs",
  showWarnings = FALSE
)


# ------------------------------------------------------------
# 8. Plot 1: Age distribution by outcome
# ------------------------------------------------------------

p1 <- ggplot(
  df_clean,
  aes(
    x = age,
    fill = death_event
  )
) +
  geom_histogram(
    bins = 20,
    position = "identity",
    alpha = 0.6
  ) +
  labs(
    title = "Age Distribution by Heart Failure Outcome",
    x = "Age in Years",
    y = "Number of Patients",
    fill = "Outcome"
  ) +
  theme_minimal()

print(p1)

ggsave(
  filename = "figs/fig_01_age_hist.png",
  plot = p1,
  dpi = 200,
  width = 7,
  height = 5
)


# ------------------------------------------------------------
# 9. Plot 2: Ejection fraction by outcome
# ------------------------------------------------------------

p2 <- ggplot(
  df_clean,
  aes(
    x = death_event,
    y = ejection_fraction,
    fill = death_event
  )
) +
  geom_violin(
    trim = FALSE,
    alpha = 0.6
  ) +
  geom_boxplot(
    width = 0.20,
    alpha = 0.8
  ) +
  labs(
    title = "Ejection Fraction by Heart Failure Outcome",
    x = "Outcome",
    y = "Ejection Fraction (%)",
    fill = "Outcome"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none"
  )

print(p2)

ggsave(
  filename = "figs/fig_02_ejection_fraction_outcome.png",
  plot = p2,
  dpi = 200,
  width = 7,
  height = 5
)


# ------------------------------------------------------------
# 10. Plot 3: Correlation heatmap
# ------------------------------------------------------------

# Select clinically relevant numeric variables
numeric_data <- df_clean |>
  select(
    age,
    cpk,
    ejection_fraction,
    platelets,
    serum_creatinine,
    serum_sodium,
    follow_up_days
  )

# Calculate correlation matrix
corr <- cor(
  numeric_data,
  use = "pairwise.complete.obs"
)

# Convert the matrix into a tidy table
corr_df <- as.data.frame(as.table(corr))

# Rename the correlation columns
names(corr_df) <- c(
  "variable_1",
  "variable_2",
  "correlation"
)

p3 <- ggplot(
  corr_df,
  aes(
    x = variable_1,
    y = variable_2,
    fill = correlation
  )
) +
  geom_tile() +
  geom_text(
    aes(label = round(correlation, 2)),
    size = 3
  ) +
  coord_equal() +
  labs(
    title = "Correlation Heatmap of Numeric Clinical Variables",
    x = NULL,
    y = NULL,
    fill = "Correlation"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    )
  )

print(p3)

ggsave(
  filename = "figs/fig_03_corr_heatmap.png",
  plot = p3,
  dpi = 200,
  width = 8,
  height = 6
)


# ------------------------------------------------------------
# 11. Plot 4: Age and serum creatinine by outcome
# ------------------------------------------------------------

p4 <- ggplot(
  df_clean,
  aes(
    x = age,
    y = serum_creatinine,
    color = death_event
  )
) +
  geom_point(
    alpha = 0.7,
    size = 2
  ) +
  geom_smooth(
    method = "lm",
    se = FALSE
  ) +
  labs(
    title = "Age and Serum Creatinine by Heart Failure Outcome",
    x = "Age in Years",
    y = "Serum Creatinine (mg/dL)",
    color = "Outcome"
  ) +
  theme_minimal()

print(p4)

ggsave(
  filename = "figs/fig_04_age_creatinine.png",
  plot = p4,
  dpi = 200,
  width = 7,
  height = 5
)


# ------------------------------------------------------------
# 12. Supporting EDA summaries
# ------------------------------------------------------------

# Number and percentage of each outcome
outcome_summary <- df_clean |>
  count(death_event) |>
  mutate(
    percentage = round(
      100 * n / sum(n),
      1
    )
  )

print(outcome_summary)


# Median clinical measurements by outcome
outcome_statistics <- df_clean |>
  group_by(death_event) |>
  summarise(
    patient_count = n(),
    median_age = median(age),
    median_ejection_fraction =
      median(ejection_fraction),
    median_serum_creatinine =
      median(serum_creatinine),
    median_serum_sodium =
      median(serum_sodium),
    median_follow_up_days =
      median(follow_up_days)
  )

print(outcome_statistics)


# Death outcome by age group
age_group_summary <- df_clean |>
  count(age_group, death_event) |>
  group_by(age_group) |>
  mutate(
    percentage = round(
      100 * n / sum(n),
      1
    )
  )

print(age_group_summary)


# Death outcome by reduced ejection fraction
ef_summary <- df_clean |>
  count(reduced_ef, death_event) |>
  group_by(reduced_ef) |>
  mutate(
    percentage = round(
      100 * n / sum(n),
      1
    )
  )

print(ef_summary)


# ------------------------------------------------------------
# 13. Narrative findings
# ------------------------------------------------------------

bullets <- c(
  paste0(
    "The cleaned dataset contains ",
    nrow(df_clean),
    " patients and ",
    ncol(df_clean),
    " variables, including the two new features."
  ),
  
  "The original dataset contained no missing values, so no patient records were removed during cleaning.",
  
  "There were 203 patients who survived and 96 patients who died during the follow-up period.",
  
  "Approximately 32.1% of the patients experienced a death event, showing that the outcome classes are moderately imbalanced.",
  
  "The median age was 65 years among patients who died, compared with 60 years among patients who survived.",
  
  "Figure 1 shows that death events were more common among older patients, although the age distributions of the two outcome groups still overlap.",
  
  "The median ejection fraction was 30% among patients who died and 38% among patients who survived.",
  
  "Figure 2 shows that patients who died generally had lower ejection fractions than patients who survived.",
  
  "About 40.1% of patients with an ejection fraction below 40% died, compared with about 19.7% of patients whose ejection fraction was at least 40%.",
  
  "Serum creatinine values were generally higher among patients who died, with a median of 1.3 mg/dL compared with 1.0 mg/dL among survivors.",
  
  "Figure 3 indicates that most numeric clinical measurements had weak or moderate linear correlations, suggesting that the variables measure different aspects of patient health.",
  
  "Figure 4 shows that serum creatinine varies considerably across patient ages, but high creatinine values appear more frequently among patients who died."
)

cat(
  "FINDINGS:\n",
  paste0(
    "- ",
    bullets,
    collapse = "\n"
  )
)


# ------------------------------------------------------------
# 14. Save the cleaned dataset
# ------------------------------------------------------------

write_csv(
  df_clean,
  "heart_failure_clean.csv"
)
# ------------------------------------------------------------
# 15. Prepare variables for modeling
# ------------------------------------------------------------

model_data <- df_clean |>
  select(
    -patient_id,
    -follow_up_days,
    -age_group,
    -reduced_ef
  ) |>
  drop_na()

# Confirm variable types
glimpse(model_data)

# Confirm outcome counts
table(model_data$death_event)

# ------------------------------------------------------------
# 16. Set seed and create 70/30 train-test split
# ------------------------------------------------------------

set.seed(230)

idx <- createDataPartition(
  model_data$death_event,
  p = 0.70,
  list = FALSE
)

train <- model_data[idx, ]
test <- model_data[-idx, ]

# Check split dimensions
dim(train)
dim(test)

# Check outcome balance in each group
prop.table(table(train$death_event))
prop.table(table(test$death_event))


# ------------------------------------------------------------
# 17. Fit logistic regression model
# ------------------------------------------------------------

fit <- glm(
  death_event ~ .,
  data = train,
  family = binomial()
)

# Print full model results
summary(fit)


# ------------------------------------------------------------
# 18. Generate test-set predictions
# ------------------------------------------------------------

# Predicted probability of death
pred_prob <- predict(
  fit,
  newdata = test,
  type = "response"
)

# Classify patients using a 0.50 cutoff
pred_class <- ifelse(
  pred_prob >= 0.50,
  "Died",
  "Survived"
)

pred_class <- factor(
  pred_class,
  levels = c("Survived", "Died")
)


# ------------------------------------------------------------
# 19. Confusion matrix
# ------------------------------------------------------------

cm <- confusionMatrix(
  data = pred_class,
  reference = test$death_event,
  positive = "Died"
)

print(cm)


# ------------------------------------------------------------
# 20. Compute evaluation metrics
# ------------------------------------------------------------

accuracy <- as.numeric(
  cm$overall["Accuracy"]
)

precision <- as.numeric(
  cm$byClass["Pos Pred Value"]
)

recall <- as.numeric(
  cm$byClass["Sensitivity"]
)

specificity <- as.numeric(
  cm$byClass["Specificity"]
)

f1 <- as.numeric(
  cm$byClass["F1"]
)

roc_obj <- roc(
  response = test$death_event,
  predictor = pred_prob,
  levels = c("Survived", "Died"),
  quiet = TRUE
)

auc_value <- as.numeric(
  auc(roc_obj)
)

metrics <- tibble(
  model = "Logistic Regression",
  accuracy = accuracy,
  precision = precision,
  recall = recall,
  specificity = specificity,
  f1_score = f1,
  roc_auc = auc_value
)

print(metrics)

# Save metrics table
write_csv(
  metrics,
  "metrics_table.csv"
)


# ------------------------------------------------------------
# 21. Multicollinearity diagnostic
# ------------------------------------------------------------

vif_results <- car::vif(fit)

print(vif_results)

# Convert VIF results into a table
if (is.matrix(vif_results)) {
  
  vif_table <- as.data.frame(vif_results) |>
    rownames_to_column("variable")
  
} else {
  
  vif_table <- tibble(
    variable = names(vif_results),
    vif = as.numeric(vif_results)
  )
}

print(vif_table)

write_csv(
  vif_table,
  "vif_table.csv"
)


# ------------------------------------------------------------
# 22. Influential-point diagnostic
# ------------------------------------------------------------

cook_values <- cooks.distance(fit)

cook_threshold <- 4 / nrow(train)

influential_points <- which(
  cook_values > cook_threshold
)

cat(
  "Cook's distance threshold:",
  round(cook_threshold, 4),
  "\n"
)

cat(
  "Number of potentially influential observations:",
  length(influential_points),
  "\n"
)

print(influential_points)


# ------------------------------------------------------------
# 23. Create figures folder
# ------------------------------------------------------------

dir.create(
  "figs",
  showWarnings = FALSE
)


# ------------------------------------------------------------
# 24. Plot 1: ROC curve
# ------------------------------------------------------------

p1 <- ggroc(
  roc_obj,
  linewidth = 1
) +
  geom_abline(
    intercept = 1,
    slope = 1,
    linetype = "dashed"
  ) +
  coord_equal() +
  labs(
    title = paste0(
      "ROC Curve for Logistic Regression (AUC = ",
      round(auc_value, 3),
      ")"
    ),
    x = "1 - Specificity",
    y = "Sensitivity"
  ) +
  theme_minimal()

print(p1)

ggsave(
  filename = "figs/fig_01_roc_curve.png",
  plot = p1,
  dpi = 200,
  width = 7,
  height = 5
)


# ------------------------------------------------------------
# 25. Plot 2: Confusion matrix heatmap
# ------------------------------------------------------------

cm_table <- as.data.frame(
  cm$table
)

names(cm_table) <- c(
  "Prediction",
  "Actual",
  "Count"
)

p2 <- ggplot(
  cm_table,
  aes(
    x = Actual,
    y = Prediction,
    fill = Count
  )
) +
  geom_tile() +
  geom_text(
    aes(label = Count),
    size = 6
  ) +
  labs(
    title = "Logistic Regression Confusion Matrix",
    x = "Actual Outcome",
    y = "Predicted Outcome",
    fill = "Patients"
  ) +
  theme_minimal()

print(p2)

ggsave(
  filename = "figs/fig_02_confusion_matrix.png",
  plot = p2,
  dpi = 200,
  width = 6,
  height = 5
)


# ------------------------------------------------------------
# 26. Plot 3: Cook's distance
# ------------------------------------------------------------

cook_df <- tibble(
  observation = seq_along(cook_values),
  cooks_distance = cook_values
)

p3 <- ggplot(
  cook_df,
  aes(
    x = observation,
    y = cooks_distance
  )
) +
  geom_col() +
  geom_hline(
    yintercept = cook_threshold,
    linetype = "dashed"
  ) +
  labs(
    title = "Cook's Distance for Training Observations",
    subtitle = "Points above the dashed line may be influential",
    x = "Training Observation",
    y = "Cook's Distance"
  ) +
  theme_minimal()

print(p3)

ggsave(
  filename = "figs/fig_03_cooks_distance.png",
  plot = p3,
  dpi = 200,
  width = 7,
  height = 5
)


# ------------------------------------------------------------
# 27. Model interpretation bullets
# ------------------------------------------------------------

interpretation <- c(
  paste0(
    "The logistic regression model achieved an accuracy of ",
    round(accuracy * 100, 1),
    "% on the test data."
  ),
  
  paste0(
    "The model's precision was ",
    round(precision * 100, 1),
    "%, meaning this percentage of patients predicted to die actually experienced a death event."
  ),
  
  paste0(
    "The model's recall was ",
    round(recall * 100, 1),
    "%, meaning it identified this percentage of the patients who died."
  ),
  
  paste0(
    "The specificity was ",
    round(specificity * 100, 1),
    "%, showing how well the model identified patients who survived."
  ),
  
  paste0(
    "The ROC-AUC was ",
    round(auc_value, 3),
    ", which summarizes how well the model separated patients who died from patients who survived."
  ),
  
  "The confusion matrix shows that the model made both correct and incorrect classifications, so its predictions should support rather than replace clinical judgment.",
  
  "The VIF results were used to determine whether the predictors contained problematic multicollinearity.",
  
  paste0(
    length(influential_points),
    " training observations exceeded the Cook's distance screening threshold and may have had greater influence on the fitted model."
  )
)

cat(
  "MODEL INTERPRETATION:\n",
  paste0(
    "- ",
    interpretation,
    collapse = "\n"
  )
)
