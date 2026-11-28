# Shared data preparation and feature engineering
suppressPackageStartupMessages(library(dplyr))

EDU_LABS <- c("Graduate school", "University", "High school", "Other")
MAR_LABS <- c("Married", "Single", "Other")

load_credit <- function(path = "data/UCI_Credit_Card.csv") {
  d <- read.csv(path, check.names = TRUE)
  names(d)[names(d) == "default.payment.next.month"] <- "default"
  names(d)[names(d) == "PAY_0"] <- "PAY_1"
  d$EDUCATION <- ifelse(d$EDUCATION %in% c(0, 5, 6), 4, d$EDUCATION)
  d$MARRIAGE  <- ifelse(d$MARRIAGE == 0, 3, d$MARRIAGE)
  d
}

add_features <- function(d) {
  pay  <- as.matrix(d[paste0("PAY_", 1:6)])
  bill <- as.matrix(d[paste0("BILL_AMT", 1:6)])
  pamt <- as.matrix(d[paste0("PAY_AMT", 1:6)])
  d$sex       <- factor(ifelse(d$SEX == 1, "Male", "Female"), levels = c("Female", "Male"))
  d$education <- factor(EDU_LABS[d$EDUCATION], levels = EDU_LABS)
  d$marriage  <- factor(MAR_LABS[d$MARRIAGE], levels = MAR_LABS)
  d$age_band  <- cut(d$AGE, c(20, 25, 30, 35, 40, 50, 60, 100), right = FALSE,
                     labels = c("21-24", "25-29", "30-34", "35-39", "40-49", "50-59", "60+"))
  d$log_limit  <- log(d$LIMIT_BAL)
  d$max_delay  <- apply(pay, 1, max)
  d$n_late     <- rowSums(pay > 0)
  d$util_avg   <- pmin(pmax(rowMeans(bill) / d$LIMIT_BAL, 0), 1.5)
  d$pay_ratio  <- pmin(rowSums(pamt) / (rowSums(pmax(bill, 0)) + 1), 1)
  d$bill_trend <- pmin(pmax((bill[, 1] - bill[, 6]) / d$LIMIT_BAL, -1), 1)
  d$avg_bill   <- rowMeans(bill)
  d$pay1_cat   <- factor(pmin(d$PAY_1, 4), levels = c(0, -2, -1, 1, 2, 3, 4),
                         labels = c("Revolving", "No consumption", "Paid in full", "1m late", "2m late", "3m late", "4m+ late"))
  for (k in 2:6) d[[paste0("late_", k)]] <- pmax(d[[paste0("PAY_", k)]], 0)
  d$last_pay_ratio <- pmin(d$PAY_AMT1 / (pmax(d$BILL_AMT2, 0) + 1), 1)
  d$log_last_pay   <- log1p(d$PAY_AMT1)
  d$status <- factor(ifelse(d$PAY_1 <= -1, "Paid in full",
                     ifelse(d$PAY_1 == 0, "Revolving (min. paid)",
                     ifelse(d$PAY_1 == 1, "1 month late", "2+ months late"))),
                     levels = c("Paid in full", "Revolving (min. paid)", "1 month late", "2+ months late"))
  d
}

MODEL_FORMULA <- default ~ log_limit + AGE + sex + education + marriage + pay1_cat +
  late_2 + late_3 + late_4 + late_5 + late_6 + util_avg + pay_ratio + last_pay_ratio + log_last_pay + bill_trend

risk_grade <- function(pd) {
  cut(pd, c(-Inf, 0.08, 0.15, 0.25, 0.45, Inf), labels = c("A", "B", "C", "D", "E"))
}
