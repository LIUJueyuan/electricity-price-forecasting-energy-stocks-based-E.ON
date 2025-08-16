# Probabilistic Day-Ahead Electricity Price Forecasting in Germany

This repository contains the code and data processing pipeline for the project:

**"Do electricity price forecasts help to predict returns of energy stocks?  
An empirical analysis of the German stock market."**

The study investigates whether probabilistic forecasts of electricity prices can improve the prediction of energy stock returns (e.g., E.ON) in Germany.

---

## 📂 Project Structure
- `data/` – raw and processed datasets (not included due to size/availability)
- `notebooks/` – Jupyter notebooks for preprocessing, modeling, and evaluation
- `src/` – core Python scripts for forecasting and regression models
- `results/` – output figures, tables, and evaluation metrics
- `README.md` – project overview

---

## ⚡ Methodology

1. **Electricity Price Forecasting**
   - Data source: ENTSO-E (2017–2025, hourly)
   - Preprocessing: timestamp standardization, missing value imputation, outlier detection & Winsorization
   - Models:
     - ARX (Autoregressive with Exogenous variables)
     - MARX (hourly regressions)
     - QRA (Quantile Regression Averaging for probabilistic forecasts)
   - Rolling window evaluation to simulate real-world deployment

2. **Energy Stock Return Prediction**
   - Stock data: E.ON, market controls (DAX, Gas, VDAXNEW, WTI)
   - Methods:
     - Rolling regressions with HAC inference
     - Classification models (Random Forest, Logistic Regression)
   - Evaluation:
     - Regression: MSE, MAE, R², residual diagnostics
     - Classification: accuracy, sensitivity, specificity

---

## 📊 Key Findings
- Electricity prices contain **predictive information** for energy stock returns.
- **Regression models** capture magnitude but have limited explanatory power (R² ≈ 0.12).
- **Classification models** achieve higher directional accuracy (82%), especially for predicting uptrends.
- Combining regression & classification provides more robust and actionable predictions.

---