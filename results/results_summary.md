# Quantitative Results Summary

All numbers reproduced from `src/progetto_stat.R` on the Seoul Bike dataset
(8,465 operating hours → **2,117** four-hour blocks).

## 1. Demand model (linear regression on log-rentals)

| Metric | Value |
|---|---|
| Parameters (saturated model) | 25 |
| Adjusted R² | 0.7701 |
| AIC / BIC (selected model) | 3177.7 / 3307.8 |
| Box-Cox optimal λ | 0.24 (log, λ=0, is near-optimal) |
| Weekend effect (β) | −0.26 on log scale ≈ **−23%** demand |
| Weekend effect after removing Cook points | −0.216 (Δ = 17%, sign unchanged) |

### Out-of-sample validation (RMSE)

| Scheme | log scale | rentals / block |
|---|---|---|
| In-sample (all data) | 0.507 | 1,127 |
| 10-fold cross-validation | 0.522 | 1,141 |
| Whole-day hold-out (unseen days) | 0.667 | 1,038 |

→ No severe overfitting; the day-level hold-out is the strictest, deployment-like test.

## 2. High-demand classifier (logistic regression, target: rentals > 3,500 / 4h)

| Metric | Value |
|---|---|
| Positive class (peaks) | 715 / 2,117 = **33.8%** |
| AUC (in-sample) | **0.920** |
| AUC (unseen days hold-out) | **0.931** |
| Hosmer-Lemeshow p-value | 0.060 → calibrated |
| Accuracy @ threshold 0.5 | 79–82% (baseline "never peak" = 66%) |
| Sensitivity / Specificity @ cost-optimal threshold | 96.8% / 70.5% |

## 3. Cost-aware decision (value created)

Decision: pre-position 250 extra bikes in blocks where `P(peak) > C_FP/(C_FP+C_FN)`.

**Assumptions (NOT in the dataset):** relocation cost `C_FP = €200`, missed-peak cost `C_FN = €750`. Optimal threshold = 200/950 ≈ **0.21**.

| Policy | Yearly cost (assumed) |
|---|---|
| Model (cost-tuned threshold) | €99,850 |
| Naive "always deploy" | €280,400 |
| Naive "never deploy" | €536,250 |
| **Saving vs best naive** | **≈ €180,500** |

The model misses only **23 of 715** peaks. A sensitivity analysis confirms the saving stays positive across all reasonable cost ratios — the qualitative conclusion does not depend on the exact assumed figures.
