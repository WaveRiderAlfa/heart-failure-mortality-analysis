# Heart Failure Mortality Analysis
# Author: Alfayed Valme

required_packages <- c("tidyverse", "janitor", "caret", "pROC", "car")
missing_packages <- required_packages[!required_packages %in% rownames(installed.packages())]
if (length(missing_packages) > 0) install.packages(missing_packages)

library(tidyverse)
library(janitor)
library(caret)
library(pROC)
library(car)

dir.create("outputs", showWarnings = FALSE)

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

if (is.na(data_path)) stop("The expected CSV was not found in the UCI download.")
raw <- readr::read_csv(data_path, show_col_types = FALSE)

df_clean <- raw |>
  clean_names() |>
  rename(
    cpk = creatinine_phosphokinase,
    follow_up_days = time
  ) |>
  mutate(
    patient_id = row_number(),
    across(
      c(anaemia, diabetes, high_blood_pressure, smoking),
      ~ factor(.x, levels = c(0, 1), labels = c("No", "Yes"))
    ),
    sex = factor(sex, levels = c(0, 1), labels = c("Female", "Male")),
    death_event = factor(
      death_event,
      levels = c(0, 1),
      labels = c("Survived", "Died")
    ),
    age_group = case_when(
      age < 50 ~ "Under 50",
      age < 65 ~ "50-64",
      TRUE ~ "65+"
    ),
    reduced_ef = if_else(
      ejection_fraction < 40,
      "Reduced EF",
      "Not Reduced EF"
    )
  )

write_csv(df_clean, "outputs/heart_failure_clean.csv")

model_data <- df_clean |>
  select(-patient_id, -follow_up_days, -age_group, -reduced_ef) |>
  drop_na()

set.seed(230)
split_index <- createDataPartition(
  model_data$death_event,
  p = 0.70,
  list = FALSE
)

train <- model_data[split_index, ]
test <- model_data[-split_index, ]

model <- glm(death_event ~ ., data = train, family = binomial())
predicted_probability <- predict(model, newdata = test, type = "response")
predicted_class <- factor(
  if_else(predicted_probability >= 0.50, "Died", "Survived"),
  levels = c("Survived", "Died")
)

confusion <- confusionMatrix(
  predicted_class,
  test$death_event,
  positive = "Died"
)

roc_object <- roc(
  test$death_event,
  predicted_probability,
  levels = c("Survived", "Died"),
  quiet = TRUE
)

metrics <- tibble(
  model = "Logistic Regression",
  accuracy = unname(confusion$overall["Accuracy"]),
  precision = unname(confusion$byClass["Pos Pred Value"]),
  recall = unname(confusion$byClass["Sensitivity"]),
  specificity = unname(confusion$byClass["Specificity"]),
  f1_score = unname(confusion$byClass["F1"]),
  roc_auc = as.numeric(auc(roc_object))
)

write_csv(metrics, "outputs/model_metrics.csv")
write_csv(
  tibble(observation = seq_along(cooks.distance(model)), cooks_distance = cooks.distance(model)),
  "outputs/cooks_distance.csv"
)

png("outputs/roc_curve.png", width = 1000, height = 800)
plot(roc_object, main = "Heart Failure Mortality Model ROC Curve")
dev.off()

print(summary(model))
print(metrics)
print(vif(model))
print(confusion)
