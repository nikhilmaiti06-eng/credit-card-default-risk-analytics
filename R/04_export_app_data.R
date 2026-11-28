# Prepare the compact files read by the dashboard
suppressPackageStartupMessages(library(dplyr))
source("R/00_features.R")
d <- load_credit() %>% add_features()
set.seed(2026)
glm_fit <- glm(MODEL_FORMULA, data = d[-readRDS("outputs/test_index.rds"), ], family = binomial())
d$pd <- as.numeric(predict(glm_fit, d, type = "response"))
d$grade <- risk_grade(d$pd)
port <- d %>% transmute(id = ID, limit = LIMIT_BAL, age = AGE, age_band, sex, education, marriage, status,
  pay1 = PAY_1, n_late, max_delay, util = util_avg, pay_ratio, bill = BILL_AMT1, exposure = pmax(BILL_AMT1, 0),
  default, pd = round(pd, 4), grade)
write.csv(port, "app/data/portfolio.csv", row.names = FALSE)
heat <- do.call(rbind, lapply(1:6, function(k) {
  x <- d[[paste0("PAY_", k)]]; x <- pmin(x, 4)
  data.frame(month = paste0("M-", k), status = x, clients = ave(x, x, FUN = length), default = ave(d$default, x, FUN = mean))[!duplicated(x), ]
}))
write.csv(heat, "app/data/status_heatmap.csv", row.names = FALSE)
for (f in c("model_comparison", "roc_points", "decile_lift", "cost_curve", "risk_grades", "feature_importance", "model_meta",
            "information_value", "logistic_coefficients", "scorecard_coefficients", "headline_kpis", "test_scores",
            "linear_regression_coefficients", "linear_regression_performance", "logistic_calibration"))
  file.copy(paste0("outputs/", f, ".csv"), paste0("app/data/", f, ".csv"), overwrite = TRUE)
file.copy("R/00_features.R", "app/features.R", overwrite = TRUE)
