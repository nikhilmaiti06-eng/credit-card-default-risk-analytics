# Machine learning benchmark, cost-based cut-off and expected-loss risk grading
suppressPackageStartupMessages({library(dplyr); library(ggplot2); library(pROC); library(glmnet); library(ranger); library(gbm)})
source("R/00_features.R")
navy <- "#1b2a41"; teal <- "#1f7a8c"; red <- "#d1495b"; gold <- "#edae49"; grey <- "#8d99ae"
th <- theme_minimal(base_size = 12) + theme(plot.title = element_text(face = "bold", color = navy),
        plot.subtitle = element_text(color = grey), panel.grid.minor = element_blank())

d <- load_credit() %>% add_features()
test_id <- readRDS("outputs/test_index.rds")
train <- d[-test_id, ]; test <- d[test_id, ]

ks_stat <- function(y, p) { r <- roc(y, p, quiet = TRUE); max(r$sensitivities + r$specificities - 1) }
metrics <- function(name, y, p) data.frame(model = name, auc = as.numeric(auc(roc(y, p, quiet = TRUE))),
  gini = 2 * as.numeric(auc(roc(y, p, quiet = TRUE))) - 1, ks = ks_stat(y, p), brier = mean((p - y)^2),
  logloss = -mean(y * log(pmax(p, 1e-6)) + (1 - y) * log(pmax(1 - p, 1e-6))))

# 1 Logistic regression
glm_fit <- glm(MODEL_FORMULA, data = train, family = binomial())
p_lr <- predict(glm_fit, test, type = "response")

# 2 Lasso logistic (cross-validated)
Xtr <- model.matrix(MODEL_FORMULA, train)[, -1]; Xte <- model.matrix(MODEL_FORMULA, test)[, -1]
set.seed(2026); cv <- cv.glmnet(Xtr, train$default, family = "binomial", alpha = 1, type.measure = "auc", nfolds = 5)
p_lasso <- as.numeric(predict(cv, Xte, s = "lambda.1se", type = "response"))

# 3 Random forest and 4 gradient boosting use the full raw feature set
raw_vars <- c("LIMIT_BAL", "AGE", "sex", "education", "marriage", paste0("PAY_", 1:6),
              paste0("BILL_AMT", 1:6), paste0("PAY_AMT", 1:6), "util_avg", "pay_ratio", "n_late", "max_delay", "bill_trend")
tr_ml <- train[, c("default", raw_vars)]; te_ml <- test[, raw_vars]
set.seed(2026)
rf <- ranger(factor(default) ~ ., data = tr_ml, num.trees = 500, mtry = 6, min.node.size = 30,
             probability = TRUE, importance = "permutation")
p_rf <- predict(rf, te_ml)$predictions[, "1"]
set.seed(2026)
gb <- gbm(default ~ ., data = tr_ml, distribution = "bernoulli", n.trees = 800, interaction.depth = 3,
          shrinkage = 0.02, n.minobsinnode = 40, bag.fraction = .7, cv.folds = 5, verbose = FALSE)
best <- gbm.perf(gb, method = "cv", plot.it = FALSE)
p_gb <- predict(gb, te_ml, n.trees = best, type = "response")

y <- test$default
comp <- rbind(metrics("Logistic regression", y, p_lr), metrics("Lasso logistic", y, p_lasso),
              metrics("Random forest", y, p_rf), metrics("Gradient boosting", y, p_gb))
comp[-1] <- round(comp[-1], 4)
write.csv(comp, "outputs/model_comparison.csv", row.names = FALSE); print(comp)

scores <- data.frame(id = test$ID, actual = y, limit = test$LIMIT_BAL, exposure = pmax(test$BILL_AMT1, 0),
  logistic = p_lr, lasso = p_lasso, random_forest = p_rf, gradient_boosting = p_gb)
write.csv(scores, "outputs/test_scores.csv", row.names = FALSE)

# ROC curve points
roc_pts <- do.call(rbind, lapply(c(logistic = "logistic", lasso = "lasso", random_forest = "random_forest", gradient_boosting = "gradient_boosting"), function(m) {
  r <- roc(y, scores[[m]], quiet = TRUE); data.frame(model = m, fpr = 1 - r$specificities, tpr = r$sensitivities)
}))
roc_pts <- roc_pts %>% group_by(model) %>% slice(round(seq(1, n(), length.out = min(n(), 300)))) %>% ungroup()
write.csv(roc_pts, "outputs/roc_points.csv", row.names = FALSE)
lab_m <- c(logistic = "Logistic", lasso = "Lasso", random_forest = "Random forest", gradient_boosting = "Gradient boosting")
roc_pts$model <- lab_m[roc_pts$model]
p_roc <- ggplot(roc_pts, aes(fpr, tpr, color = model)) + geom_line(linewidth = 1) +
  geom_abline(linetype = 2, color = grey) + scale_color_manual(values = c(teal, gold, navy, red)) +
  labs(title = "ROC curves on the hold-out set", subtitle = "9,000 unseen customers; gradient boosting and logistic regression are close",
       x = "False positive rate", y = "True positive rate", color = NULL) + th + theme(legend.position = "bottom")
ggsave("figures/11_roc_curves.png", p_roc, width = 7.5, height = 5.5, dpi = 150)

# Deciles and lift for the best model
best_m <- comp$model[which.max(comp$auc)]
best_col <- c("Logistic regression" = "logistic", "Lasso logistic" = "lasso", "Random forest" = "random_forest", "Gradient boosting" = "gradient_boosting")[best_m]
scores$pd <- scores[[best_col]]
dec <- scores %>% mutate(decile = 11 - ntile(pd, 10)) %>% group_by(decile) %>%
  summarise(customers = n(), avg_pd = mean(pd), default_rate = mean(actual), defaults = sum(actual), .groups = "drop") %>%
  arrange(decile) %>% mutate(lift = default_rate / mean(scores$actual), cum_capture = cumsum(defaults) / sum(defaults))
write.csv(dec, "outputs/decile_lift.csv", row.names = FALSE)
p_dec <- ggplot(dec, aes(factor(decile), default_rate)) + geom_col(fill = teal, width = .7) +
  geom_line(aes(y = avg_pd, group = 1), color = red, linewidth = 1) + geom_point(aes(y = avg_pd), color = red) +
  geom_hline(yintercept = mean(scores$actual), linetype = 2, color = grey) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = paste0("Default rate by risk decile (", best_m, ")"),
       subtitle = "Bars: realised default rate. Red line: predicted PD. Decile 1 = riskiest 10%", x = "Risk decile", y = "Default rate") + th
ggsave("figures/12_decile_lift.png", p_dec, width = 8, height = 4.8, dpi = 150)

# Feature importance (random forest permutation + gbm relative influence)
imp <- data.frame(feature = names(rf$variable.importance), rf_importance = as.numeric(rf$variable.importance))
gi <- summary(gb, n.trees = best, plotit = FALSE); imp$gbm_influence <- gi$rel.inf[match(imp$feature, gi$var)]
imp <- imp %>% arrange(desc(rf_importance)); write.csv(imp, "outputs/feature_importance.csv", row.names = FALSE)
p_imp <- imp %>% slice_head(n = 12) %>% ggplot(aes(reorder(feature, rf_importance), rf_importance)) +
  geom_col(fill = navy, width = .7) + coord_flip() +
  labs(title = "What the random forest relies on", subtitle = "Permutation importance (drop in AUC when a feature is shuffled)",
       x = NULL, y = "Importance") + th
ggsave("figures/13_feature_importance.png", p_imp, width = 8, height = 5, dpi = 150)

# Cost-based cut-off: a missed default costs LGD x exposure, a wrongly declined good customer costs forgone margin
LGD <- 0.60; MARGIN <- 0.10
cuts <- seq(.05, .95, by = .01)
cost_curve <- do.call(rbind, lapply(cuts, function(t) {
  flag <- scores$pd >= t
  fn <- sum(scores$exposure[!flag & scores$actual == 1]) * LGD
  fp <- sum(scores$exposure[flag & scores$actual == 0]) * MARGIN
  data.frame(cutoff = t, missed_default_loss = fn, forgone_margin = fp, total_cost = fn + fp,
             approval_rate = mean(!flag), default_rate_approved = mean(scores$actual[!flag]))
}))
write.csv(cost_curve, "outputs/cost_curve.csv", row.names = FALSE)
opt <- cost_curve[which.min(cost_curve$total_cost), ]; print(opt)
p_cost <- ggplot(cost_curve, aes(cutoff, total_cost / 1e6)) + geom_line(color = navy, linewidth = 1) +
  geom_vline(xintercept = opt$cutoff, color = red, linetype = 2) +
  scale_x_continuous(labels = scales::percent) +
  labs(title = "Choosing the decline cut-off by cost, not by accuracy",
       subtitle = sprintf("Assumes LGD %.0f%%, margin on a good account %.0f%%. Optimal cut-off %.0f%% PD", 100 * LGD, 100 * MARGIN, 100 * opt$cutoff),
       x = "Decline customers with PD at or above", y = "Total cost (NT$ millions)") + th
ggsave("figures/14_cost_curve.png", p_cost, width = 8, height = 4.8, dpi = 150)

# Risk grades and expected loss
scores$grade <- risk_grade(scores$pd)
grades <- scores %>% group_by(grade) %>% summarise(customers = n(), avg_pd = mean(pd), realised_default = mean(actual),
  expected_loss = sum(pd * LGD * exposure), realised_loss = sum(actual * LGD * exposure), exposure = sum(exposure), .groups = "drop") %>%
  mutate(share_customers = customers / sum(customers), share_exposure = exposure / sum(exposure))
write.csv(grades, "outputs/risk_grades.csv", row.names = FALSE); print(grades)
p_gr <- ggplot(grades, aes(grade)) + geom_col(aes(y = realised_default), fill = teal, width = .65) +
  geom_point(aes(y = avg_pd), color = red, size = 3) + scale_y_continuous(labels = scales::percent) +
  labs(title = "Risk grades A to E: predicted vs realised default", subtitle = "Bars: realised. Dots: model PD. Grades separate risk monotonically",
       x = "Risk grade", y = "Default rate") + th
ggsave("figures/15_risk_grades.png", p_gr, width = 7.5, height = 4.6, dpi = 150)
meta <- data.frame(best_model = best_m, LGD = LGD, MARGIN = MARGIN, optimal_cutoff = opt$cutoff)
write.csv(meta, "outputs/model_meta.csv", row.names = FALSE)
