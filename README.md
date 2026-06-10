# 🚲 Seoul Bike-Sharing — Demand Modelling & Operational Decisions

![R](https://img.shields.io/badge/R-4.x-276DC3?logo=r&logoColor=white)
![Domain](https://img.shields.io/badge/domain-data%20science-0B3954)
![Methods](https://img.shields.io/badge/methods-regression%20%7C%20logistic%20%7C%20ROC%2FAUC-1C7293)
![Validation](https://img.shields.io/badge/validation-cross--validation%20%2B%20hold--out-2E8B57)
![License](https://img.shields.io/badge/license-MIT-green)

> From a statistical model to an operational decision: **how much capacity to deploy**, and **when it pays off to add bikes**, for a city bike-sharing service.

This project models the hourly demand of the Seoul public bike-sharing system and turns the model into two business-facing answers: a **demand forecast with calibrated uncertainty** (how many rentals to expect) and a **cost-aware early-warning classifier** (when to pre-position extra bikes). It combines classical statistical rigour (assumption checks, model selection, influence diagnostics, joint inference) with a decision-theoretic layer that quantifies the **value created in euros**.

**Keywords:** `data science` · `regression analysis` · `demand forecasting` · `logistic regression` · `ROC` · `AUC` · `cross-validation` · `prediction intervals` · `model selection (AIC/BIC)` · `Box-Cox` · `cost-sensitive classification` · `R` · `time-aware validation`

---

## 🎯 Results at a glance — value created

| Question | Result |
|---|---|
| Variance of demand explained (adjusted R²) | **≈ 0.77** |
| Out-of-sample error (entire unseen days) | RMSE ≈ **1,038 rentals / 4h block** |
| Overfitting check (CV vs in-sample, log scale) | 0.52 vs 0.51 → **none severe** |
| Weekend effect on demand (all else equal) | **−23%**, robust to influential points |
| High-demand classifier — discrimination (AUC) | **0.92** in-sample · **0.93** on unseen days |
| Classifier calibration (Hosmer–Lemeshow p-value) | **0.06** → well calibrated |
| Peaks correctly anticipated (recall) | **96.8%** (misses only 23 of 715) |
| **Estimated yearly saving vs best naive policy** | **≈ €180,500** *(under stated cost assumptions)* |

<p align="center">
  <img src="figures/roc_sweep.gif" width="430" alt="ROC curve with sweeping operating point"/>
</p>
<p align="center"><i>Classifier performance: as the decision threshold moves, sensitivity vs false-alarm trade-off traced along the ROC curve (AUC = 0.92).</i></p>

> ⚠️ **Honesty note.** The dataset contains **no cost or revenue figures**. The euro savings rest on *explicit, stated assumptions* (relocation cost €200, missed-peak cost €750) and are accompanied by a sensitivity analysis showing the conclusion holds across a wide range of cost ratios.

---

## 🧠 Problem & approach

The Seoul Bike dataset gives, for every hour of one year, the number of bike rentals plus weather and calendar variables. The target is the **rental count**, which is highly right-skewed and heteroscedastic.

Key modelling choices (see `src/progetto_stat.R`):

- **Log transform** of the response to stabilise variance (validated formally with **Box-Cox**, λ ≈ 0.24).
- **Aggregation into 4-hour blocks** (2,117 blocks): reduces short-term autocorrelation and, by the Central Limit Theorem, regularises the response.
- **Cyclical encoding** (sine/cosine) of hour and month, so 23:00 and 00:00 are neighbours.
- **Quadratic temperature** term — demand drops in both cold and extreme heat.
- **Multicollinearity control**: dew point removed (r = 0.91 with temperature).
- **Interactions** `temp:season` and `temp:hour`, motivated by the exploratory hourly-by-season profile.

---

## 📊 Selected figures

| Distribution & log transform | Hourly profile by season |
|---|---|
| ![dist](figures/01_distribution_log.png) | ![profile](figures/02_hourly_profile_by_season.png) |

| Assumption checks (QQ · residuals · Box-Cox) | Influence diagnostics (Cook · leverage) |
|---|---|
| ![assumptions](figures/03_assumptions_qq_resid_boxcox.png) | ![influence](figures/04_influence_cook_leverage.png) |

| Joint 95% confidence ellipse | Prediction: confidence vs prediction interval |
|---|---|
| ![ellipse](figures/05_joint_confidence_ellipse.png) | ![cipi](figures/06_prediction_ci_vs_pi.png) |

| ROC curve (AUC = 0.92) | Business value: savings vs relocation cost |
|---|---|
| ![roc](figures/07_roc_auc.png) | ![savings](figures/08_cost_savings_eur.png) |

---

## 🔬 Method highlights

**1. Linear demand model.** Saturated model (25 parameters) pruned by **backward stepwise selection**; AIC and BIC agree on removing the same three terms (`visibility`, `solar`, `wind:rainfall`) — a sign of a robust structure. Adjusted R² ≈ 0.77.

**2. Assumption validation.** QQ-plot (heavy tails, but CLT keeps t-tests valid at n = 2,117), residuals-vs-fitted (homoscedasticity restored by the log), and Box-Cox confirming the log is near-optimal and interpretable as percentage changes.

**3. Influence & robustness.** Cook's distance, leverage and studentised residuals. The key weekend coefficient moves only from −0.260 to −0.216 (17%) after removing influential points — the effect is real, not an artefact.

**4. Joint inference.** A 95% confidence **ellipse** for the weekend effect and its summer interaction; the origin falls outside → the weekend effect is significant, and summer does *not* reverse it.

**5. Forecast + uncertainty (Point 8).** Confidence interval (mean) vs prediction interval (single block); the prediction band is ~10× wider on the log scale, which drives the safety buffer for capacity planning.

**6. Out-of-sample validation.** 10-fold cross-validation **and** a stricter *whole-day* hold-out (no block of a test day seen in training) — the honest, deployment-like test.

**7. Cost-aware classification (Point 9).** Logistic model for `P(rentals > 3500)`, evaluated by **ROC/AUC** and **Hosmer-Lemeshow** calibration; the operating threshold is chosen from the **cost ratio** `C_FP / (C_FP + C_FN)`, not the default 0.5, turning the model into a deploy / don't-deploy rule.

---

## 📁 Repository structure

```
Seoul-Bike-Demand-Analysis/
├── README.md
├── LICENSE
├── .gitignore
├── data/
│   └── SeoulBikeData.csv          # raw dataset (UCI / Seoul Open Data)
├── src/
│   └── progetto_stat.R            # full analysis (R)
├── figures/                       # exported charts + animated ROC
│   ├── 01_distribution_log.png ... 08_cost_savings_eur.png
│   └── roc_sweep.gif
└── results/
    └── results_summary.md         # quantitative results & assumptions
```

---

## ▶️ How to run

```r
# from the repository root
install.packages(c("car","MASS","leaps","ellipse","faraway",
                   "RColorBrewer","corrplot","pROC","ResourceSelection"))
source("src/progetto_stat.R")
```

The script reads `data/SeoulBikeData.csv`, builds the features, fits all models and reproduces the figures and the quantitative results above.

---

## 📦 Data

Seoul Bike Sharing Demand — hourly rental counts for one year with weather (temperature, humidity, wind, visibility, solar radiation, rainfall, snowfall) and calendar variables (season, holiday, functioning day). Non-operating days (`Functioning = No`) are removed before modelling.

---

## 📄 License

Released under the **MIT License** — see [`LICENSE`](LICENSE).

*Academic project (Statistical Inference) reworked as a data-science portfolio piece. Code comments are in Italian; documentation in English.*
