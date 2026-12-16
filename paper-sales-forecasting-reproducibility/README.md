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

## 📁 Repository Structure & Script Pipeline

```text
.
├── data/
│   ├── Data penjualan kertas Fix.xlsx       # Curated raw daily sales dataset (93 case-sensitive SKUs)
│   └── Data_Kertas_Lolos_Screening.xlsx     # Screened 68-week ISO-8601 time series (N = 23 SKUs)
├── R/
│   └── Script_cauchy_AD_CV2.R                      # Single unified R script with section headers
├── Fig/
│   ├── Figure1_ADI_CV2.pdf                  # Syntetos–Boylan quadrant plot (55-week window)
│   └── Figure2_Dupleks310.pdf               # Full 68-week weekly sales series for SKU Dupleks310
└── outputs/
    ├── Tahap1_Weekly_Sales_dan_Screening.xlsx
    ├── Tahap2_Klasifikasi_ADI_CV2.xlsx
    ├── Tahap3_Hasil_Peramalan_dan_Metrik.xlsx
    ├── Tahap3B_Spesifikasi_Parameter_4_Model.xlsx
    └── Tahap4_Uji_Statistik_Friedman_Nemenyi_Fisher.xlsx
```

### Overview of `R/Script_cauchy_AD_CV2.R` Sections

1. **Stage 1: Data Preprocessing & ISO-8601 Weekly Screening**
   * Maps daily sales transactions (5 August 2022 – 15 November 2023) onto a complete $T = 68$ ISO-8601 weekly grid (`2022-W31` to `2023-W46`).
   * Populates zero-transaction weeks with $0$ rather than treating them as missing values.
   * Filters SKUs requiring $\ge 5$ positive weekly demand observations ($N = 23$ SKUs retained).

2. **Stage 2: ADI & $CV^2$ Categorization (55-Week Initial Training Window)**
   * Computes demand characteristics strictly using the first **55-week** initial training window (`2022-W31` to `2023-W33`, $t = 1, \dots, 55$) to prevent look-ahead leakage.
   * Applies consistent Syntetos–Boylan boundary rules:
     * **Smooth:** $\text{ADI} \le 1.32$ and $CV^2 \le 0.49$
     * **Erratic:** $\text{ADI} \le 1.32$ and $CV^2 > 0.49$
     * **Intermittent:** $\text{ADI} > 1.32$ and $CV^2 \le 0.49$
     * **Lumpy:** $\text{ADI} > 1.32$ and $CV^2 > 0.49$

3. **Stage 3: Rolling-Origin Forecasting**
   * Executes 10 expanding-window rolling origins ($t \in \{55, 56, \dots, 64\}$) with a four-week forecast horizon ($h = 4$) across 13 out-of-sample test weeks ($t = 56, \dots, 68$).
   * Evaluates four models: `auto.arima`, `ets`, Croston (`tsintermittent::crost(..., type = "croston")`), and SBA (`tsintermittent::crost(..., type = "sba")`).
   * Computes five accuracy and bias metrics: $\text{MAE}$, $\text{MASE}$, $\text{RMSE}$, $\text{ME}$, and $|\text{ME}|$.

4. **Stage 4: Inferential Statistical Tests**
   * Executes Fisher's Exact Test on the active contingency tables, the Friedman rank-sum test (mean ranks), and post-hoc Nemenyi pairwise comparisons.

5. **Stage 5: Publication Figures**
   * Generates high-resolution vector PDF plots (`Fig/Figure1_ADI_CV2.pdf` and `Fig/Figure2_Dupleks310.pdf`).
---

## 🚀 Instructions for Reproduction

To replicate all outputs reported in the paper:

1. **Clone or Download the Repository:**
   ```bash
   git clone [https://github.com/mir2876/paper-sales-forecasting-reproducibility.git](https://github.com/mir2876/paper-sales-forecasting-reproducibility.git)
cd paper-sales-forecasting-reproducibility
   ```

2. **Open Project & Run Script:**
   - Open `paper-sales-forecasting.Rproj` or set working directory to project root in RStudio.
   - Run the complete analysis script:
     ```R
     source("R/Script_cauchy_AD_CV2.R")
     ```

3. **Outputs Location:**
    - Evaluated metrics (Tahap1_*.xlsx through Tahap4_*.xlsx) are saved to outputs/ as Excel workbooks.
    - Generated visualizations (Figure1_ADI_CV2.pdf and Figure2_Dupleks310.pdf) are saved to Fig/.
