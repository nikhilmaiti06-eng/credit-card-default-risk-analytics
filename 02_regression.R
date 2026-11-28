# Linear regression (credit-limit drivers) and logistic regression (default probability)
suppressPackageStartupMessages({library(dplyr); library(ggplot2); library(pROC)})
source("R/00_features.R")
navy <- "#1b2a41"; teal <- "#1f7a8c"; red <- "#d1495b"; gold <- "#edae49"; grey <- "#8d99ae"
th <- theme_minimal(base_size = 12) + theme(plot.title = element_text(face = "bold", color = navy),
        plot.subtitle = element_text(color = grey), panel.grid.minor = element_blank())

d <- load_credit() %>% add_features()
set.seed(2026)
test_id <- sample(seq_len(nrow(d)), round(.3 * nrow(d)))
train <- d[-test_id, ]; test <- d[test_id, ]
saveRDS(test_id, "outputs/test_index.rds")

## ---- A. Linear regression: modelling credit exposure (outstanding balance) -------
# Exposure at default (EAD) drives expected loss, so we model the log of a client's
# average outstanding bill from the credit limit and client profile.
d$log_exposure <- log(pmax(d$avg_bill, 1000))
train <- d[-test_id, ]; test <- d[test_id, ]
lm_fit <- lm(log_exposure ~ log_limit + AGE + sex + education + marriage + PAY_1 + n_late, data = train)
s <- summary(lm_fit)
lm_tab <- data.frame(term = rownames(s$coefficients), s$coefficients, row.names = NULL)
names(lm_tab) <- c("term", "estimate", "std_error", "t_value", "p_value")
lm_tab$pct_effect_on_exposure <- round(100 * (exp(lm_tab$estimate) - 1), 1)
write.csv(lm_tab, "outputs/linear_regression_coefficients.csv", row.names = FALSE)
pred_lm <- predict(lm_fit, test)
lm_perf <- data.frame(model = "OLS: log(avg outstanding balance)", r2_train = s$r.squared, adj_r2 = s$adj.r.squared,
  rmse_test_log = sqrt(mean((test$log_exposure - pred_lm)^2)), mae_test_log = mean(abs(test$log_exposure - pred_lm)),
  n_train = nrow(train))
write.csv(lm_perf, "outputs/linear_regression_performance.csv", row.names = FALSE)
cat("\nOLS R2:", round(s$r.squared, 3), " test RMSE (log):", round(lm_perf$rmse_test_log, 3), "\n")
print(lm_tab %>% select(term, estimate, p_value, pct_effect_on_exposure))

diag <- data.frame(fitted = fitted(lm_fit), resid = resid(lm_fit))
p_diag <- ggplot(diag, aes(fitted, resid)) + geom_point(alpha = .08, color = teal) +
  geom_hline(yintercept = 0, color = red) + geom_smooth(se = FALSE, color = gold, method = "gam") +
  labs(title = "Linear regression diagnostics: residuals vs fitted",
       subtitle = "Model for log(average outstanding balance); credit limit is the dominant driver of exposure",
       x = "Fitted log(exposure)", y = "Residual") + th
ggsave("figures/08_linear_regression_diagnostics.png", p_diag, width = 9, height = 4.8, dpi = 150)

## ---- B. Logistic regression: probability of default ---------------------------------
glm_fit <- glm(MODEL_FORMULA, data = train, family = binomial())
gs <- summary(glm_fit)$coefficients
ci <- suppressMessages(confint.default(glm_fit))
lg <- data.frame(term = rownames(gs), estimate = gs[, 1], std_error = gs[, 2], z_value = gs[, 3], p_value = gs[, 4],
                 odds_ratio = exp(gs[, 1]), or_low = exp(ci[, 1]), or_high = exp(ci[, 2]), row.names = NULL)
write.csv(lg, "outputs/logistic_coefficients.csv", row.names = FALSE)
cat("\nLogistic regression (odds ratios):\n"); print(lg %>% mutate(across(where(is.numeric), ~round(., 3))) %>% select(term, odds_ratio, or_low, or_high, p_value))

null_dev <- glm_fit$null.deviance; res_dev <- glm_fit$deviance
cat("McFadden pseudo-R2:", round(1 - res_dev / null_dev, 4), "\n")

pd_test <- predict(glm_fit, test, type = "response")
roc_lr <- roc(test$default, pd_test, quiet = TRUE)
cat("Logistic test AUC:", round(auc(roc_lr), 4), "\n")

# Forest plot of odds ratios (continuous variables are on different scales; labelled per unit)
lab <- c(log_limit = "ln(credit limit), +1", AGE = "Age, +1 year", sexMale = "Male (vs female)",
         educationUniversity = "University (vs graduate)", `educationHigh school` = "High school (vs graduate)",
         educationOther = "Other education", marriageSingle = "Single (vs married)", marriageOther = "Marital: other",
         `pay1_catNo consumption` = "Last month: no consumption", `pay1_catPaid in full` = "Last month: paid in full",
         `pay1_cat1m late` = "Last month: 1 month late", `pay1_cat2m late` = "Last month: 2 months late",
         `pay1_cat3m late` = "Last month: 3 months late", `pay1_cat4m+ late` = "Last month: 4+ months late",
         late_2 = "Months late 2 months ago, +1", late_3 = "Months late 3 months ago, +1", late_4 = "Months late 4 months ago, +1",
         late_5 = "Months late 5 months ago, +1", late_6 = "Months late 6 months ago, +1",
         util_avg = "Utilisation, +100 pts", pay_ratio = "Payment ratio (6m), +100 pts",
         last_pay_ratio = "Last payment ratio, +100 pts", log_last_pay = "ln(last payment), +1", bill_trend = "Bill trend, +100 pts")
fp <- lg %>% filter(term != "(Intercept)") %>% mutate(label = ifelse(term %in% names(lab), lab[term], term),
        sig = p_value < .05)
p_or <- ggplot(fp, aes(reorder(label, odds_ratio), odds_ratio, color = sig)) +
  geom_hline(yintercept = 1, linetype = 2, color = grey) +
  geom_pointrange(aes(ymin = or_low, ymax = or_high), size = .5) + coord_flip() + scale_y_log10() +
  scale_color_manual(values = c(`TRUE` = red, `FALSE` = grey), labels = c("Not significant", "p < 0.05")) +
  labs(title = "Logistic regression: odds ratios for default", subtitle = "Odds ratio > 1 raises default risk (log scale, 95% CI)",
       x = NULL, y = "Odds ratio", color = NULL) + th
ggsave("figures/09_logistic_odds_ratios.png", p_or, width = 9, height = 5.8, dpi = 150)

# Calibration of the logistic model
cal <- data.frame(pd = pd_test, y = test$default) %>% mutate(bin = ntile(pd, 10)) %>%
  group_by(bin) %>% summarise(pred = mean(pd), obs = mean(y), .groups = "drop")
write.csv(cal, "outputs/logistic_calibration.csv", row.names = FALSE)
p_cal <- ggplot(cal, aes(pred, obs)) + geom_abline(linetype = 2, color = grey) +
  geom_line(color = teal) + geom_point(size = 3, color = teal) +
  scale_x_continuous(labels = scales::percent) + scale_y_continuous(labels = scales::percent) +
  labs(title = "Logistic model calibration", subtitle = "Predicted vs observed default rate by risk decile (test set)",
       x = "Predicted default probability", y = "Observed default rate") + th
ggsave("figures/10_logistic_calibration.png", p_cal, width = 6.5, height = 5, dpi = 150)

# Save a compact, deployable coefficient table for the dashboard scorer
write.csv(data.frame(term = names(coef(glm_fit)), coef = unname(coef(glm_fit))), "outputs/scorecard_coefficients.csv", row.names = FALSE)
