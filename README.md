# Credit Card Default Risk Analytics

End-to-end credit risk project on 30,000 credit card customers: exploratory analysis, linear and logistic regression, machine learning benchmarks, a cost-based approval policy, expected-loss risk grading, and an interactive R Shiny dashboard.

**Question:** which customers will miss their payment next month, and how should a lender act on that prediction?

## Headline results (9,000 unseen customers)

| Model | AUC | Gini | KS |
|---|---|---|---|
| Logistic regression (scorecard) | 0.767 | 0.533 | 0.405 |
| Lasso logistic | 0.763 | 0.526 | 0.399 |
| Random forest | 0.779 | 0.559 | 0.416 |
| Gradient boosting | 0.786 | 0.572 | 0.423 |

- Overall default rate is 22.1%. The riskiest 10% of customers default at 69.6% (3.2x lift) and capture 32% of all defaults. The riskiest 30% capture about 63%.
- Repayment status last month is by far the strongest signal: customers two months late have roughly 11x the odds of default of customers who pay the minimum.
- A cost-based cut-off at 12% PD approves 41% of applicants and cuts the default rate among approved customers from 21.8% to 7.2%.
- Risk grades A to E are monotonic: realised default rises from 4.7% (A) to 63.1% (E), and expected loss tracks realised loss closely in every grade.
- A simple logistic scorecard is within 2 AUC points of gradient boosting while staying fully explainable, which matters for regulated lending.

## Dashboard preview

![Dashboard tour](images/dashboard_tour.gif)

| Portfolio | Decisioning |
|---|---|
| ![Portfolio](images/1_portfolio.png) | ![Decisioning](images/5_decisioning.png) |
| **Machine learning** | **Applicant scorer** |
| ![ML](images/4_machine_learning.png) | ![Scorer](images/6_applicant_scorer.png) |

## Reports

- [Component 1: proposal and exploratory analysis](reports/Component1_Proposal.pdf)
- [Component 2: models, results and dashboard](reports/Component2_Dashboard_Report.pdf)

## What is inside

| Stage | Script | Output |
|---|---|---|
| Data prep and features | `R/00_features.R` | utilisation, payment ratio, delinquency counts, bill trend |
| Exploratory analysis | `R/01_eda.R` | default by status, age, limit, utilisation, correlations, information value |
| Regression | `R/02_regression.R` | OLS model of credit exposure, logistic PD model with odds ratios and calibration |
| Machine learning | `R/03_machine_learning.R` | lasso, random forest, gradient boosting, ROC, deciles, cost curve, risk grades |
| Dashboard data | `R/04_export_app_data.R` | compact files read by the app |
| Dashboard | `app/app.R` | seven-tab Shiny app |
| Reports | `reports/` | Component 1 and 2 write-ups (R Markdown source and PDF) |

## Methods

- **Linear regression:** OLS on log average outstanding balance (the exposure at default), driven mainly by credit limit and profile. R-squared 0.16.
- **Logistic regression:** probability of default from repayment history, utilisation, payment behaviour and demographics. McFadden R-squared 0.18, hold-out AUC 0.767, well calibrated across deciles.
- **Machine learning:** cross-validated lasso, random forest (ranger) and gradient boosting (gbm) on the same 70/30 split.
- **Credit risk framing:** information value and weight of evidence screening, Gini and KS, calibration, lift, cost-based cut-off using loss given default and margin, expected loss as PD x LGD x exposure, grades A to E.

## Dashboard

Tabs: Portfolio, Behaviour, Regression, Machine learning, Decisioning (adjustable LGD, margin and cut-off), Applicant scorer (live PD and grade for a hypothetical customer), Data.

To run locally:

```r
install.packages(c("shiny", "bslib", "plotly", "DT", "dplyr"))
shiny::runApp("app")
```

To rebuild every result from the raw data:

```r
install.packages(c("dplyr", "ggplot2", "pROC", "glmnet", "ranger", "gbm", "tidyr", "scales"))
source("R/run_all.R")
source("R/04_export_app_data.R")
```

## Data

UCI Default of Credit Card Clients (Yeh and Lien, 2009): 30,000 Taiwanese card holders, April to September 2005, with credit limit, demographics, six months of repayment status, bills and payments, and whether the customer defaulted the next month. File: `data/UCI_Credit_Card.csv`. Original source: Default of Credit Card Clients Dataset on Kaggle (UCI Machine Learning Repository): https://www.kaggle.com/datasets/uciml/default-of-credit-card-clients-dataset . A copy is kept in this repository so the code and dashboard run without a download.

## Limitations

The data is from one issuer in one country and period, and the target is a single-month default. LGD and margin are assumptions set in the policy sliders, not observed values. Demographic fields such as sex, age and marital status are shown for analysis only and would be excluded from a production credit model under fair-lending rules.

Author: Ritam Kumar Maity, M.Sc. Data Science, Chennai Mathematical Institute.
