# Machine Learning Analysis of Authentication Behaviour Associated with Lateral Movement

An end-to-end **R** machine learning pipeline and interactive **R Shiny** dashboard for detecting credential-based lateral movement in enterprise authentication logs using the **Los Alamos National Laboratory (LANL)** cyber-security dataset.

---

## Overview

Credential-based lateral movement occurs when an attacker uses valid stolen credentials to move across machines inside a network. Because individual logins appear legitimate, detection requires analyzing behavioral patterns over time.

This project implements a complete workflow—**data streaming, cleaning, behavioral feature engineering, feature reduction, chronological modeling, and interactive alert inspection**—to identify key behavioral indicators and surface high-risk authentication events.

---

## Pipeline & Methodology

### 1. Data Ingestion & Cleaning (`01_ingest_eda.R`)
- Streamed a **36-hour chronological window** around the first red-team event from `auth.txt.gz` (**26,316,913** raw rows).
- Converted `"?"` placeholders to `NA` without dropping rows.
- Filtered out **66.2%** automated system/machine accounts (`SYSTEM`, `LOCAL SERVICE`, `NETWORK SERVICE`, `ANONYMOUS`, `$@`), retaining **8,893,655 human-user logins**.
- Joined ground-truth labels from `redteam.txt.gz` (**8,893,630 normal** vs. **25 lateral movement attacks**).

### 2. Behavioral Feature Engineering & Reduction (`02_features_reduction.R`)
- Sorted all 8,893,655 human logins chronologically and engineered **19 behavioral features** capturing hourly login bursts, multi-host fan-out, inter-login time gaps, destination user concentration, cumulative login counts, and failure rates.
- Constructed a **200,025-row** modeling dataset (`200,000` randomly sampled normal logins + all `25` attacks).
- **Feature Reduction:**
  - Removed **7 low-variance features** (`caret::nearZeroVar`) and **2 highly correlated features** (`caret::findCorrelation`, cutoff `0.85`), reducing **19 → 10 pruned features**.
  - Built an alternative **8-component PCA set** (`prcomp`, retaining `>= 90%` variance) for comparison.

### 3. Chronological Modeling & Evaluation (`03_models_eval.R`)
- Split data strictly by time into **Training (187,426 rows, 17 attacks)** and **Unseen Test (12,599 rows, 8 attacks)** with class weighting applied during training.
- **Pruned 10 features** outperformed Full (19) and PCA (8) on Top-50 Recall (**87.5%**) and training speed (**3.35s**), while preserving human-readable behavioral names.

#### Model Comparison (Unseen Test Set, Pruned 10 Features)

| Model | PR-AUC | ROC-AUC | Best F1 | Top-50 Recall |
| :--- | :---: | :---: | :---: | :---: |
| **Random Forest (`ranger`, 200 trees)** | **0.4866** | 0.9340 | **0.5455** | **87.5%** (7/8 attacks) |
| XGBoost | 0.2465 | 0.8713 | 0.4286 | 37.5% (3/8 attacks) |
| Logistic Regression | 0.0377 | 0.9919 | 0.0727 | 75.0% (6/8 attacks) |

#### Top Behavioral Indicators (Random Forest Permutation Importance)
1. `user_hour_logins` (35.5% share) — Sudden bursts in a user's hourly login count
2. `dst_hour_unique_users` (16.6% share) — Unusual concentration of users accessing one target PC
3. `time_since_prev` (13.1% share) — Rapid back-to-back logins within seconds
4. `user_hour_unique_dst` (11.6% share) — Multi-computer fan-out within one hour

---

## Interactive Dashboard (`app.R`)

A 3-tab **R Shiny** application for reviewing results and triaging alerts:
1. **Network Overview:** Dataset cleaning breakdown, class imbalance, and logon-type distribution.
2. **Model Results & Indicators:** Feature reduction comparison, model selection metrics, and behavioral importance ranking.
3. **Live Alert Inspector:** Interactive risk-threshold slider to filter and inspect the highest-risk authentication events in the unseen test window.

---

## Repository Structure

```text
├── 01_ingest_eda.R          # Stream 36-hour LANL window, clean data, label attacks, EDA charts
├── 02_features_reduction.R  # 19 behavioral features, sampling, nearZeroVar, correlation & PCA
├── 03_models_eval.R         # Chronological split, model training, PR-AUC/F1/Top-50 evaluation
├── app.R                    # 3-tab R Shiny interactive dashboard
├── outputs/                 # Generated evaluation CSVs and EDA/model PNG charts
└── .gitignore               # Excludes raw LANL data/ and large .rds files
