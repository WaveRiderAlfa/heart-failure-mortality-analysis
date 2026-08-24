# Heart Failure Mortality Analysis

An end-to-end analysis of clinical records from 299 heart-failure patients. The project uses exploratory data analysis and an interpretable logistic regression model to estimate mortality during follow-up.

## Results

- Test accuracy: **79.5%**
- ROC-AUC: **0.787**
- Precision: **75.0%**
- Recall: **53.6%**
- Specificity: **91.7%**
- Statistically significant predictors: age, ejection fraction, and serum creatinine

The model ranks risk reasonably well, but its limited sensitivity means it should be treated as an educational analysis—not a clinical decision tool.

## Workflow

1. Standardize field names and recode binary clinical variables.
2. Engineer age-group and reduced-ejection-fraction features.
3. Explore outcome balance, distributions, correlations, and clinical relationships.
4. Build a stratified 70/30 train-test split using seed 230.
5. Fit a logistic regression model without patient ID, follow-up time, or redundant engineered fields.
6. Evaluate classification metrics, ROC-AUC, multicollinearity, and influential observations.

## Repository contents

- `src/analysis.R` — reproducible cleaning, modeling, evaluation, and diagnostics
- `data/heart_failure_clinical_records.csv` — de-identified source data
- `docs/final-report.docx` — complete written report
- `docs/presentation.pptx` — project presentation

## Run the analysis

Open the repository as the working directory in RStudio, then run:

```r
source("src/analysis.R")
```

Required R packages: `tidyverse`, `janitor`, `caret`, `pROC`, and `car`.

## Data source

[Heart Failure Clinical Records](https://archive.ics.uci.edu/dataset/519/heart+failure+clinical+records), originally analyzed by Chicco and Jurman (2020). The dataset is de-identified and released under CC BY 4.0.

## Author

Alfayed Valme
