# Diabetes Risk Classification with Logistic Regression

A reproducible R project comparing a glucose-only logistic regression model with a multivariable model using glucose and blood pressure to estimate diabetes outcome probability.

## Project highlights

- Compares univariable and multivariable logistic regression.
- Uses a deterministic, outcome-stratified 80/20 train/test split.
- Selects classification thresholds using training data only.
- Reports held-out accuracy, sensitivity, specificity, precision, balanced accuracy, and ROC-AUC.
- Exports model coefficients, test metrics, ROC curves, and a probability curve.
- Uses base R only; no package installation is required.

## Run the analysis

Requirements: R 4.0 or later and an internet connection for the initial dataset download.

```sh
git clone https://github.com/Kolinx25/Logistics_Regression_for_predicting_diabetes_probability.git
cd Logistics_Regression_for_predicting_diabetes_probability
Rscript Script.R
```

The script downloads the dataset to `data/diabetes.csv` on its first run and writes generated files to `results/`. Both directories are excluded from version control so downloaded data and machine-generated results are not mistaken for source files.

## Dataset and preprocessing

The analysis uses the [Pima Indians Diabetes dataset](https://raw.githubusercontent.com/plotly/datasets/master/diabetes.csv), served in Plotly's public datasets repository. Rows with missing or non-finite model inputs, zero glucose or blood pressure measurements, or outcomes other than 0/1 are excluded. The zero-value filter treats those measurements as invalid rather than physiologically plausible observations.

The test set is held out from model fitting and threshold selection. The Youden-J threshold is chosen using training predictions separately for each model, then applied to its test predictions. ROC-AUC is calculated from test probabilities without a classification threshold.

## Outputs

| File | Description |
| --- | --- |
| `results/test_metrics.csv` | Held-out model metrics and training-selected threshold |
| `results/model_coefficients.csv` | Logistic regression coefficient estimates and inference statistics |
| `results/roc_curves.png` | ROC curves on the held-out test set |
| `results/glucose_probability.png` | Glucose-only predicted probability curve with training observations |

## Limitations

This is an educational portfolio project, not a clinical decision tool. The dataset is small and population-specific; the reported test results are from a single split and do not establish clinical validity, transportability, or causal relationships. External validation and careful clinical review would be necessary before any real-world use.
