# Reproducibility Package: ADI–CV² Classification in Forecasting Model Selection

[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](https://opensource.org/licenses/MIT)
[![R Version](https://img.shields.io/badge/R-v4.4.2-blue.svg)](https://www.r-project.org/)

This repository contains the complete R code pipeline, parameter settings, curated datasets, and evaluation scripts required to reproduce all empirical findings, figures, and statistical tests reported in the manuscript **"ADI–CV² Classification in Forecasting Model Selection: Empirical Evidence from Paper Sales"** submitted to *CAUCHY: Jurnal Matematika Murni dan Aplikasi*.

---

## 💻 Software Requirements
All computations were executed using **R (version 4.4.2)** and **RStudio**.

### Required R Packages
```R
install.packages(c("readxl", "writexl", "forecast", "tsintermittent"))

---
```
## 📁 Repository Structure & Script Pipeline
```
.
├── README.md
├── Script_cauchy_AD_CV2.R                                      # Single unified R script with section headers
└── paper-sales-forecasting-reproducibility/
    ├── Data penjualan kertas Fix.xlsx                          # Curated raw daily sales dataset (93 case-sensitive SKUs)
    └── Data_Kertas_Lolos_Screening.xlsx                        # Screened 68-week ISO-8601 time series (N = 23 SKUs)
```
### 📋 Overview of `Script_cauchy_AD_CV2.R` Sections

#### 1. Stage 1 — Data Preprocessing & ISO-8601 Weekly Screening
* Reads the curated daily sales dataset from `paper-sales-forecasting-reproducibility/Data penjualan kertas Fix.xlsx` (5 August 2022 – 15 November 2023).
* Aggregates transactions onto a complete **T = 68** ISO-8601 weekly grid (`2022-W31` to `2023-W46`), filling zero-transaction weeks with `0`.
* Retains SKUs with **≥ 5** positive weekly demand observations (**N = 23** SKUs).

#### 2. Stage 2 — ADI & CV² Categorization (55-Week Initial Training Window)
* Computes ADI and CV² strictly on the first **55 weeks** (`2022-W31` to `2023-W33`, *t* = 1, …, 55) to prevent look-ahead leakage.
* Applies consistent Syntetos–Boylan classification thresholds:

| Category | ADI Threshold | CV² Threshold |
| :--- | :---: | :---: |
| **Smooth** | ADI ≤ 1.32 | CV² ≤ 0.49 |
| **Erratic** | ADI ≤ 1.32 | CV² > 0.49 |
| **Intermittent** | ADI > 1.32 | CV² ≤ 0.49 |
| **Lumpy** | ADI > 1.32 | CV² > 0.49 |

#### 3. Stage 3 — Rolling-Origin Forecasting
* Runs **10 expanding-window rolling origins** (*t* ∈ {55, 56, …, 64}) with a four-week forecast horizon (*h* = 4) across 13 out-of-sample test weeks (*t* = 56, …, 68).
* Evaluates four models: `auto.arima`, `ets`, Croston (`tsintermittent::crost(..., type = "croston")`), and SBA (`tsintermittent::crost(..., type = "sba")`).
* Computes five accuracy and bias metrics: **MAE**, **MASE**, **RMSE**, **ME**, and **|ME|**.

#### 4. Stage 4 — Inferential Statistical Tests
* Executes **Fisher's Exact Test** on the active contingency tables, the **Friedman rank-sum test** (mean ranks), and **post-hoc Nemenyi** pairwise comparisons.

#### 5. Stage 5 — Publication Figures
* Generates high-resolution vector PDF plots (`Figure1_ADI_CV2.pdf` and `Figure2_Dupleks310.pdf`).
## 🚀 Instructions for Reproduction

To replicate all outputs reported in the paper:

1. **Clone or Download the Repository:**
   git clone [https://github.com/mir2876/paper-sales-forecasting-reproducibility.git](https://github.com/mir2876/paper-sales-forecasting-reproducibility.git)
cd paper-sales-forecasting-reproducibility

2. **Open Project & Run Script:**
   - Open RStudio and set the working directory to the repository root folder (the folder containing Script_cauchy_AD_CV2.R).
   - Run the complete analysis script:
     ```R
     source("R/Script_cauchy_AD_CV2.R")
     ```

3. **Generated Outputs:**
    Running Script_cauchy_AD_CV2.R automatically generates the evaluated metric workbooks (Tahap1_Weekly_Sales_dan_Screening.xlsx through Tahap4_Uji_Statistik_Friedman_Nemenyi_Fisher.xlsx) and publication figures (Figure1_ADI_CV2.pdf and Figure2_Dupleks310.pdf) in the working directory (or Fig/ subfolder created by the script).
