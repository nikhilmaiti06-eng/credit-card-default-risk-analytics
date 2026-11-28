# Exploratory data analysis: data quality, default patterns, figures
suppressPackageStartupMessages({library(dplyr); library(tidyr); library(ggplot2)})
source("R/00_features.R")
dir.create("figures", showWarnings = FALSE); dir.create("outputs", showWarnings = FALSE)

navy <- "#1b2a41"; teal <- "#1f7a8c"; red <- "#d1495b"; gold <- "#edae49"; grey <- "#8d99ae"
th <- theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", color = navy),
        plot.subtitle = element_text(color = grey), panel.grid.minor = element_blank())

d <- load_credit() %>% add_features()
cat("Rows:", nrow(d), " Default rate:", round(mean(d$default), 4), "\n")
cat("Missing values:", sum(is.na(d)), " Duplicate IDs:", sum(duplicated(d$ID)), "\n")

rate_by <- function(d, v) d %>% group_by(.data[[v]]) %>%
  summarise(clients = n(), default_rate = mean(default), .groups = "drop") %>%
  rename(level = 1) %>% mutate(variable = v, level = as.character(level))

seg <- bind_rows(rate_by(d, "status"), rate_by(d, "age_band"), rate_by(d, "education"),
                 rate_by(d, "marriage"), rate_by(d, "sex"),
                 rate_by(d %>% mutate(limit_band = cut(LIMIT_BAL, c(0, 50e3, 100e3, 200e3, 300e3, 1e7),
                      labels = c("<=50k", "50-100k", "100-200k", "200-300k", ">300k"))), "limit_band"),
                 rate_by(d %>% mutate(util_band = cut(util_avg, c(-Inf, .1, .3, .6, .9, Inf),
                      labels = c("<10%", "10-30%", "30-60%", "60-90%", ">90%"))), "util_band"))
write.csv(seg, "outputs/segment_default_rates.csv", row.names = FALSE)

# 1 default by latest repayment status
p1 <- d %>% group_by(PAY_1) %>% summarise(n = n(), rate = mean(default), .groups = "drop") %>% filter(n >= 50) %>%
  ggplot(aes(factor(PAY_1), rate)) + geom_col(fill = teal, width = .7) +
  geom_hline(yintercept = mean(d$default), linetype = 2, color = red) +
  geom_text(aes(label = scales::percent(rate, accuracy = 1)), vjust = -.4, size = 3.4) +
  scale_y_continuous(labels = scales::percent, expand = expansion(mult = c(0, .12))) +
  labs(title = "Default risk explodes once a client falls behind",
       subtitle = "Next-month default rate by latest repayment status (dashed = portfolio average)",
       x = "Latest repayment status (-2/-1 = paid, 0 = revolving, 1+ = months late)", y = NULL) + th
ggsave("figures/01_default_by_repayment_status.png", p1, width = 9, height = 5, dpi = 150)

# 2 default by age band and limit band
p2 <- seg %>% filter(variable %in% c("age_band", "limit_band")) %>%
  mutate(level = factor(level, levels = unique(level)),
         variable = recode(variable, age_band = "Age band", limit_band = "Credit limit (NT$)")) %>%
  ggplot(aes(level, default_rate)) + geom_col(fill = navy, width = .7) +
  geom_text(aes(label = scales::percent(default_rate, accuracy = .1)), vjust = -.4, size = 3.2) +
  facet_wrap(~variable, scales = "free_x") +
  scale_y_continuous(labels = scales::percent, expand = expansion(mult = c(0, .15))) +
  labs(title = "Younger and lower-limit clients default more", x = NULL, y = NULL) + th
ggsave("figures/02_default_by_age_limit.png", p2, width = 10, height = 4.5, dpi = 150)

# 3 utilisation and payment ratio
p3 <- d %>% mutate(util = cut(util_avg, c(-Inf, 0, .2, .4, .6, .8, 1, Inf),
          labels = c("0%", "0-20%", "20-40%", "40-60%", "60-80%", "80-100%", ">100%"))) %>%
  group_by(util) %>% summarise(n = n(), rate = mean(default), .groups = "drop") %>%
  ggplot(aes(util, rate, group = 1)) + geom_line(color = red, linewidth = 1.2) + geom_point(size = 3, color = red) +
  scale_y_continuous(labels = scales::percent, limits = c(0, NA)) +
  labs(title = "Higher credit utilisation, higher default risk",
       subtitle = "Average bill over 6 months as a share of credit limit", x = "Average utilisation", y = "Default rate") + th
ggsave("figures/03_utilisation_vs_default.png", p3, width = 9, height = 4.8, dpi = 150)

# 4 correlation heatmap
vars <- c("default", "LIMIT_BAL", "AGE", "PAY_1", "PAY_2", "PAY_3", "max_delay", "n_late", "util_avg", "pay_ratio", "bill_trend")
cm <- cor(d[vars]); cmd <- as.data.frame(as.table(cm)); names(cmd) <- c("a", "b", "r")
p4 <- ggplot(cmd, aes(a, b, fill = r)) + geom_tile(color = "white") +
  geom_text(aes(label = sprintf("%.2f", r)), size = 3) +
  scale_fill_gradient2(low = red, mid = "white", high = teal, limits = c(-1, 1)) +
  labs(title = "Correlation matrix", subtitle = "Repayment-status variables are the strongest linear signals for default", x = NULL, y = NULL, fill = "r") + th +
  theme(axis.text.x = element_text(angle = 40, hjust = 1))
ggsave("figures/04_correlation_matrix.png", p4, width = 8.5, height = 7, dpi = 150)

# 5 delinquency history heatmap
hm <- d %>% select(default, starts_with("PAY_")) %>% select(-starts_with("PAY_AMT")) %>%
  pivot_longer(-default, names_to = "month", values_to = "status") %>%
  mutate(status = pmin(status, 4), month = factor(month, levels = paste0("PAY_", 6:1),
         labels = c("Apr", "May", "Jun", "Jul", "Aug", "Sep"))) %>%
  group_by(month, status) %>% summarise(rate = mean(default), n = n(), .groups = "drop") %>% filter(n >= 30)
p5 <- ggplot(hm, aes(month, factor(status), fill = rate)) + geom_tile(color = "white") +
  geom_text(aes(label = scales::percent(rate, accuracy = 1)), size = 3, color = "white") +
  scale_fill_gradient(low = teal, high = red, labels = scales::percent) +
  labs(title = "Default rate by repayment status in each of the last 6 months",
       subtitle = "Status 4 = four or more months late. Recent months matter most.",
       x = "Statement month (2005)", y = "Repayment status", fill = "Default rate") + th
ggsave("figures/05_status_heatmap.png", p5, width = 9, height = 5.2, dpi = 150)

# 6 distributions
p6 <- d %>% select(LIMIT_BAL, AGE, avg_bill, default) %>%
  mutate(default = factor(default, labels = c("No default", "Default")), avg_bill = pmax(avg_bill, 0)) %>%
  pivot_longer(-default) %>%
  mutate(name = recode(name, LIMIT_BAL = "Credit limit (NT$)", AGE = "Age", avg_bill = "Average bill (NT$)")) %>%
  ggplot(aes(value, fill = default)) + geom_density(alpha = .55, color = NA) +
  facet_wrap(~name, scales = "free") + scale_fill_manual(values = c(teal, red)) +
  labs(title = "Distribution of key variables: defaulters vs non-defaulters", x = NULL, y = NULL, fill = NULL) + th +
  theme(axis.text.y = element_blank())
ggsave("figures/06_distributions.png", p6, width = 10, height = 4, dpi = 150)

# Information value (credit-scoring standard) for binned variables
iv_calc <- function(x, y, bins = 10) {
  if (is.numeric(x) && length(unique(x)) > bins)
    x <- cut(x, unique(quantile(x, seq(0, 1, 1 / bins))), include.lowest = TRUE)
  t <- table(x, y); good <- t[, "0"] + .5; bad <- t[, "1"] + .5
  sum((good / sum(good) - bad / sum(bad)) * log((good / sum(good)) / (bad / sum(bad))))
}
iv_vars <- c("PAY_1", "PAY_2", "PAY_3", "PAY_4", "PAY_5", "PAY_6", "max_delay", "n_late", "LIMIT_BAL",
             "util_avg", "pay_ratio", "AGE", "bill_trend", "education", "marriage", "sex", "avg_bill")
iv <- data.frame(variable = iv_vars, iv = sapply(iv_vars, function(v) iv_calc(d[[v]], d$default))) %>%
  arrange(desc(iv)) %>% mutate(strength = cut(iv, c(-Inf, .02, .1, .3, Inf), labels = c("Useless", "Weak", "Medium", "Strong")))
write.csv(iv, "outputs/information_value.csv", row.names = FALSE)
p7 <- ggplot(iv, aes(reorder(variable, iv), iv, fill = strength)) + geom_col() + coord_flip() +
  scale_fill_manual(values = c(Useless = grey, Weak = gold, Medium = teal, Strong = red)) +
  labs(title = "Information value: which variables separate defaulters?",
       subtitle = "Standard credit-scoring metric (IV > 0.3 = strong predictor)", x = NULL, y = "Information value", fill = NULL) + th
ggsave("figures/07_information_value.png", p7, width = 8, height = 5.5, dpi = 150)

# headline numbers
kp <- data.frame(metric = c("clients", "default_rate", "avg_limit", "median_age", "late_share_latest_month"),
  value = c(nrow(d), mean(d$default), mean(d$LIMIT_BAL), median(d$AGE), mean(d$PAY_1 > 0)))
write.csv(kp, "outputs/headline_kpis.csv", row.names = FALSE)
print(iv); print(seg %>% filter(variable == "status"))
