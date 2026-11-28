# Credit Card Default Risk Analytics (R Shiny)
suppressPackageStartupMessages({library(shiny); library(bslib); library(plotly); library(DT); library(dplyr)})
source("features.R")
rd <- function(f) read.csv(file.path("data", paste0(f, ".csv")), check.names = FALSE, stringsAsFactors = FALSE)
port <- rd("portfolio"); port$grade <- factor(port$grade, levels = LETTERS[1:5])
port$status <- factor(port$status, levels = c("Paid in full", "Revolving (min. paid)", "1 month late", "2+ months late"))
port$age_band <- factor(port$age_band, levels = unique(port$age_band[order(port$age)]))
comp <- rd("model_comparison"); rocp <- rd("roc_points"); dec <- rd("decile_lift"); imp <- rd("feature_importance")
grades <- rd("risk_grades"); meta <- rd("model_meta"); iv <- rd("information_value"); lgc <- rd("logistic_coefficients")
sc <- rd("scorecard_coefficients"); sco <- rd("test_scores"); heat <- rd("status_heatmap"); cal <- rd("logistic_calibration")
lmc <- rd("linear_regression_coefficients"); lmp <- rd("linear_regression_performance")
best_col <- c("Logistic regression" = "logistic", "Lasso logistic" = "lasso", "Random forest" = "random_forest",
              "Gradient boosting" = "gradient_boosting")[meta$best_model]
sco$pd <- sco[[best_col]]

navy <- "#1b2a41"; teal <- "#1f7a8c"; red <- "#d1495b"; gold <- "#edae49"; grey <- "#8d99ae"
gcol <- c(A = "#2a9d8f", B = "#8ab17d", C = "#edae49", D = "#e76f51", E = "#d1495b")
pct <- function(x, d = 1) paste0(formatC(100 * x, format = "f", digits = d), "%")
ntd <- function(x) paste0("NT$ ", formatC(x / 1e6, format = "f", digits = 1, big.mark = ","), "M")
kpi <- function(label, value, sub = NULL, color = navy)
  div(class = "kpi", style = paste0("border-top:4px solid ", color), div(class = "kl", label), div(class = "kv", value), if (!is.null(sub)) div(class = "ks", sub))
lay <- function(p) p %>% layout(font = list(family = "Inter, Segoe UI, sans-serif", color = navy), paper_bgcolor = "rgba(0,0,0,0)",
  plot_bgcolor = "rgba(0,0,0,0)", margin = list(l = 55, r = 55, t = 30, b = 70), legend = list(orientation = "h", y = -0.28)) %>% config(displayModeBar = FALSE)

css <- "
body{background:#f4f6fa}
.kpi{background:#fff;border-radius:10px;padding:14px 16px;box-shadow:0 1px 4px rgba(27,42,65,.08);height:100%}
.kl{font-size:.72rem;letter-spacing:.06em;text-transform:uppercase;color:#6b7690;font-weight:600}
.kv{font-size:1.7rem;font-weight:700;color:#1b2a41;line-height:1.2}.ks{font-size:.78rem;color:#6b7690}
.card{border:none!important;box-shadow:0 1px 4px rgba(27,42,65,.08)}.card-header{font-weight:600;background:#fff!important;color:#1b2a41}
.hero{background:linear-gradient(120deg,#1b2a41,#1f7a8c);color:#fff;border-radius:12px;padding:18px 24px;margin-bottom:14px}
.hero h2{margin:0;font-weight:700;font-size:1.5rem}.hero p{margin:4px 0 0;opacity:.85}
.pdbox{text-align:center;padding:18px;border-radius:12px;color:#fff}.pdbox .big{font-size:3rem;font-weight:800;line-height:1}
.note{font-size:.82rem;color:#6b7690}"

ui <- page_navbar(
  title = "Credit Risk Analytics", theme = bs_theme(version = 5, primary = teal, base_font = font_google("Inter", local = FALSE)),
  header = tags$head(tags$style(css)), fillable = FALSE,
  nav_panel("Portfolio",
    div(class = "hero", h2("Credit card default risk"), p("30,000 Taiwanese card holders, Apr-Sep 2005. Target: default in the following month.")),
    layout_columns(col_widths = c(3, 3, 3, 3), uiOutput("k1"), uiOutput("k2"), uiOutput("k3"), uiOutput("k4")),
    layout_columns(col_widths = c(3, 9), class = "mt-3",
      card(card_header("Filters"),
        selectInput("f_edu", "Education", c("All", EDU_LABS)), selectInput("f_mar", "Marital status", c("All", MAR_LABS)),
        selectInput("f_sex", "Sex", c("All", "Female", "Male")), sliderInput("f_age", "Age", 21, 79, c(21, 79)),
        sliderInput("f_lim", "Credit limit (NT$ '000)", 10, 1000, c(10, 1000), step = 10)),
      layout_columns(col_widths = c(6, 6), card(card_header("Default rate by repayment status"), plotlyOutput("p_status", height = 300)),
        card(card_header("Risk grade mix and default"), plotlyOutput("p_grade_mix", height = 300)),
        card(card_header("Default rate by age band"), plotlyOutput("p_age", height = 300)),
        card(card_header("Default rate by utilisation"), plotlyOutput("p_util", height = 300))))),
  nav_panel("Behaviour",
    layout_columns(col_widths = c(7, 5),
      card(card_header("Repayment status over six months vs default (latest month = M-1)"), plotlyOutput("p_heat", height = 380),
           p(class = "note", "-2 no consumption, -1 paid in full, 0 revolving, 1+ months late (capped at 4). Cell label is the default rate of customers in that state.")),
      card(card_header("Information value of each variable"), plotlyOutput("p_iv", height = 380),
           p(class = "note", "IV above 0.3 is a strong predictor, 0.1 to 0.3 medium, below 0.02 useless.")))),
  nav_panel("Regression",
    layout_columns(col_widths = c(7, 5),
      card(card_header("Logistic regression: odds ratios with 95% intervals"), plotlyOutput("p_or", height = 560),
           p(class = "note", "Odds ratio above 1 raises default risk, below 1 lowers it. Continuous variables are per one unit; income-style variables are on a log scale.")),
      layout_columns(col_widths = 12,
        card(card_header("Calibration on hold-out data"), plotlyOutput("p_cal", height = 260)),
        card(card_header("Linear regression: drivers of credit exposure"), uiOutput("lm_box"), DTOutput("t_lm"))))),
  nav_panel("Machine learning",
    layout_columns(col_widths = c(5, 7),
      card(card_header("Model comparison (hold-out set)"), DTOutput("t_comp"),
           p(class = "note mt-2", "Boosting adds about two AUC points over the scorecard, which is the typical gain on this data. The scorecard stays competitive and is fully explainable.")),
      card(card_header("ROC curves"), plotlyOutput("p_roc", height = 360))),
    layout_columns(col_widths = c(6, 6), class = "mt-3",
      card(card_header("Default rate by risk decile"), plotlyOutput("p_dec", height = 330)),
      card(card_header("Feature importance (random forest, permutation)"), plotlyOutput("p_imp", height = 330)))),
  nav_panel("Decisioning",
    layout_columns(col_widths = c(3, 9),
      card(card_header("Policy assumptions"),
        sliderInput("lgd", "Loss given default", 0.2, 1, 0.6, 0.05), sliderInput("mar", "Margin on a good account", 0.02, 0.3, 0.10, 0.01),
        sliderInput("cut", "Decline if PD is at least", 0.05, 0.9, 0.12, 0.01),
        p(class = "note", "A missed default loses LGD x outstanding balance. A wrongly declined good customer loses the margin earned on their balance.")),
      div(layout_columns(col_widths = c(3, 3, 3, 3), uiOutput("d1"), uiOutput("d2"), uiOutput("d3"), uiOutput("d4")),
        layout_columns(col_widths = c(7, 5), class = "mt-3",
          card(card_header("Total cost by cut-off"), plotlyOutput("p_cost", height = 320)),
          card(card_header("Expected loss by risk grade"), plotlyOutput("p_el", height = 320))))),
    card(class = "mt-3", card_header("Risk grade summary (hold-out set)"), DTOutput("t_grades"))),
  nav_panel("Applicant scorer",
    layout_columns(col_widths = c(5, 7),
      card(card_header("Applicant profile"),
        layout_columns(col_widths = c(6, 6), numericInput("a_lim", "Credit limit (NT$)", 150000, 10000, 1000000, 10000), numericInput("a_age", "Age", 35, 21, 79),
          selectInput("a_sex", "Sex", c("Female", "Male")), selectInput("a_edu", "Education", EDU_LABS, "University"),
          selectInput("a_mar", "Marital status", MAR_LABS, "Single"), numericInput("a_bill", "Typical monthly bill (NT$)", 60000, 0, 1000000, 5000),
          numericInput("a_pay", "Typical monthly payment (NT$)", 5000, 0, 1000000, 1000), numericInput("a_last", "Last month's payment (NT$)", 5000, 0, 1000000, 1000)),
        sliderInput("a_p1", "Repayment status, last month", -2, 8, 0), sliderInput("a_p2", "2 months ago", -2, 8, 0),
        sliderInput("a_p3", "3 months ago", -2, 8, 0),
        p(class = "note", "Status: -2 no consumption, -1 paid in full, 0 revolving, 1 = one month late, and so on.")),
      div(uiOutput("a_box"), card(class = "mt-3", card_header("What moves this score"), plotlyOutput("a_drv", height = 340)))))
  ,
  nav_panel("Data", card(card_header("Portfolio data with model PD and grade"), DTOutput("t_data"), downloadButton("dl", "Download CSV", class = "mt-2"))),
  nav_spacer(), nav_item(tags$a("GitHub", href = "https://github.com/nikhilmaiti06-eng/credit-card-default-risk-analytics", target = "_blank"))
)

server <- function(input, output, session) {
  dat <- reactive({
    x <- port %>% filter(age >= input$f_age[1], age <= input$f_age[2], limit >= input$f_lim[1] * 1000, limit <= input$f_lim[2] * 1000)
    if (input$f_edu != "All") x <- x %>% filter(education == input$f_edu)
    if (input$f_mar != "All") x <- x %>% filter(marriage == input$f_mar)
    if (input$f_sex != "All") x <- x %>% filter(sex == input$f_sex)
    x })
  output$k1 <- renderUI(kpi("Customers", format(nrow(dat()), big.mark = ","), "in current filter"))
  output$k2 <- renderUI(kpi("Default rate", pct(mean(dat()$default)), "paid late next month", red))
  output$k3 <- renderUI(kpi("Avg credit limit", paste0("NT$ ", format(round(mean(dat()$limit)), big.mark = ",")), NULL, teal))
  output$k4 <- renderUI(kpi("Outstanding balance", ntd(sum(dat()$exposure)), "sum of latest bills", gold))
  bar <- function(df, x, y, col = teal) plot_ly(df, x = ~get(x), y = ~get(y), type = "bar", marker = list(color = col),
      text = ~pct(get(y)), textposition = "outside", hovertemplate = "%{x}: %{text}<extra></extra>") %>%
    layout(xaxis = list(title = ""), yaxis = list(title = "Default rate", tickformat = ".0%", rangemode = "tozero")) %>% lay()
  output$p_status <- renderPlotly({ d <- dat() %>% group_by(status) %>% summarise(r = mean(default), .groups = "drop"); bar(d, "status", "r", c(teal, "#5aa9b8", gold, red)) })
  output$p_age <- renderPlotly({ d <- dat() %>% group_by(age_band) %>% summarise(r = mean(default), .groups = "drop"); bar(d, "age_band", "r", navy) })
  output$p_util <- renderPlotly({ d <- dat() %>% mutate(u = cut(util, c(-Inf, 0, .25, .5, .75, 1, Inf), labels = c("<=0", "0-25%", "25-50%", "50-75%", "75-100%", ">100%"))) %>%
      group_by(u) %>% summarise(r = mean(default), .groups = "drop"); bar(d, "u", "r", gold) })
  output$p_grade_mix <- renderPlotly({ d <- dat() %>% group_by(grade) %>% summarise(n = n(), r = mean(default), .groups = "drop")
    plot_ly(d, x = ~grade, y = ~n, type = "bar", marker = list(color = unname(gcol[as.character(d$grade)])), name = "Customers",
            hovertemplate = "Grade %{x}<br>%{y} customers<extra></extra>") %>%
      add_trace(y = ~r, type = "scatter", mode = "lines+markers", yaxis = "y2", name = "Default rate", marker = list(color = navy), line = list(color = navy),
                hovertemplate = "%{y:.1%}<extra></extra>") %>%
      layout(yaxis = list(title = "Customers"), yaxis2 = list(overlaying = "y", side = "right", tickformat = ".0%", title = "Default rate", rangemode = "tozero"), xaxis = list(title = "Risk grade")) %>% lay() })
  output$p_heat <- renderPlotly({
    h <- heat; h$month <- factor(h$month, levels = paste0("M-", 6:1)); h$status <- factor(h$status, levels = c(-2, -1, 0, 1, 2, 3, 4), labels = c("-2", "-1", "0", "1", "2", "3", "4+"))
    plot_ly(h, x = ~month, y = ~status, z = ~default, type = "heatmap", colors = colorRampPalette(c("#e8f1f4", gold, red))(50),
            text = ~pct(default, 0), texttemplate = "%{text}", hovertemplate = "%{x}, status %{y}<br>default %{text}<extra></extra>") %>%
      layout(xaxis = list(title = "Month"), yaxis = list(title = "Repayment status")) %>% lay() })
  output$p_iv <- renderPlotly({ d <- iv %>% arrange(iv); d$variable <- factor(d$variable, levels = d$variable)
    plot_ly(d, y = ~variable, x = ~iv, type = "bar", orientation = "h", marker = list(color = teal), hovertemplate = "%{y}: IV %{x:.3f}<extra></extra>") %>%
      layout(xaxis = list(title = "Information value"), yaxis = list(title = "")) %>% lay() })
  output$p_or <- renderPlotly({ d <- lgc %>% filter(term != "(Intercept)"); d$term <- factor(d$term, levels = rev(d$term))
    plot_ly(d, x = ~odds_ratio, y = ~term, type = "scatter", mode = "markers", marker = list(color = ~ifelse(odds_ratio > 1, red, teal), size = 9),
            error_x = list(type = "data", symmetric = FALSE, array = ~or_high - odds_ratio, arrayminus = ~odds_ratio - or_low, color = grey),
            hovertemplate = "%{y}<br>OR %{x:.2f}<extra></extra>") %>%
      layout(xaxis = list(title = "Odds ratio (log scale)", type = "log"), yaxis = list(title = ""), shapes = list(list(type = "line", x0 = 1, x1 = 1, y0 = 0, y1 = 1, yref = "paper", line = list(dash = "dash", color = grey)))) %>% lay() })
  output$p_cal <- renderPlotly({ n <- names(cal); xc <- n[grepl("pred|mean_pd|avg", n)][1]; yc <- n[grepl("obs|actual|default", n)][1]
    plot_ly(cal, x = cal[[xc]], y = cal[[yc]], type = "scatter", mode = "lines+markers", marker = list(color = teal), line = list(color = teal), name = "Model") %>%
      add_lines(x = c(0, 1), y = c(0, 1), line = list(dash = "dash", color = grey), name = "Perfect") %>%
      layout(xaxis = list(title = "Predicted PD", tickformat = ".0%"), yaxis = list(title = "Observed default rate", tickformat = ".0%")) %>% lay() })
  output$lm_box <- renderUI(p(class = "note", sprintf("OLS on log(average outstanding balance): R-squared %.3f, test RMSE %.2f (log points). Credit limit is the dominant driver; each doubling of limit raises exposure by roughly %.0f%%.",
      lmp$r2_train, lmp$rmse_test_log, 100 * (2^lmc$estimate[lmc$term == "log_limit"] - 1))))
  output$t_lm <- renderDT(datatable(lmc %>% transmute(Term = term, Estimate = round(estimate, 3), `p-value` = ifelse(p_value < 0.001, "<0.001", sprintf("%.3f", p_value)), `% effect on exposure` = pct_effect_on_exposure),
      options = list(dom = "t", pageLength = 12, scrollX = TRUE), rownames = FALSE))
  output$t_comp <- renderDT(datatable(comp %>% rename(Model = model, AUC = auc, Gini = gini, KS = ks, Brier = brier, `Log loss` = logloss),
      options = list(dom = "t"), rownames = FALSE) %>% formatStyle("AUC", fontWeight = "bold"))
  output$p_roc <- renderPlotly({ r <- rocp; r$m <- c(logistic = "Logistic", lasso = "Lasso", random_forest = "Random forest", gradient_boosting = "Gradient boosting")[r$model]
    plot_ly(r, x = ~fpr, y = ~tpr, color = ~m, colors = c(navy, gold, teal, red), type = "scatter", mode = "lines") %>%
      add_lines(x = c(0, 1), y = c(0, 1), line = list(dash = "dash", color = grey), name = "Random", inherit = FALSE) %>%
      layout(xaxis = list(title = "False positive rate"), yaxis = list(title = "True positive rate")) %>% lay() })
  output$p_dec <- renderPlotly(plot_ly(dec, x = ~factor(decile), y = ~default_rate, type = "bar", marker = list(color = teal), name = "Realised",
        hovertemplate = "Decile %{x}: %{y:.1%}<extra></extra>") %>%
      add_trace(y = ~avg_pd, type = "scatter", mode = "lines+markers", name = "Predicted", marker = list(color = red), line = list(color = red)) %>%
      layout(xaxis = list(title = "Risk decile (1 = riskiest)"), yaxis = list(title = "Default rate", tickformat = ".0%")) %>% lay())
  output$p_imp <- renderPlotly({ d <- imp %>% arrange(desc(rf_importance)) %>% head(12) %>% arrange(rf_importance); d$feature <- factor(d$feature, levels = d$feature)
    plot_ly(d, y = ~feature, x = ~rf_importance, type = "bar", orientation = "h", marker = list(color = navy)) %>% layout(xaxis = list(title = "Importance"), yaxis = list(title = "")) %>% lay() })

  pol <- reactive({
    s <- sco; f <- s$pd >= input$cut
    list(fn = sum(s$exposure[!f & s$actual == 1]) * input$lgd, fp = sum(s$exposure[f & s$actual == 0]) * input$mar,
         appr = mean(!f), dr = mean(s$actual[!f]), el = sum(s$pd[!f] * s$exposure[!f]) * input$lgd) })
  output$d1 <- renderUI(kpi("Approval rate", pct(pol()$appr, 0), "of applicants", teal))
  output$d2 <- renderUI(kpi("Default rate, approved", pct(pol()$dr), paste0("vs ", pct(mean(sco$actual)), " overall"), red))
  output$d3 <- renderUI(kpi("Total cost", ntd(pol()$fn + pol()$fp), "missed losses + lost margin"))
  output$d4 <- renderUI(kpi("Expected loss, approved", ntd(pol()$el), "PD x LGD x balance", gold))
  output$p_cost <- renderPlotly({ cs <- seq(.05, .9, by = .01)
    d <- do.call(rbind, lapply(cs, function(t) { f <- sco$pd >= t
      data.frame(t = t, miss = sum(sco$exposure[!f & sco$actual == 1]) * input$lgd, lost = sum(sco$exposure[f & sco$actual == 0]) * input$mar) }))
    d$tot <- d$miss + d$lost; o <- d[which.min(d$tot), ]
    plot_ly(d, x = ~t, y = ~miss / 1e6, type = "scatter", mode = "lines", name = "Missed default loss", line = list(color = red)) %>%
      add_lines(y = ~lost / 1e6, name = "Forgone margin", line = list(color = gold)) %>% add_lines(y = ~tot / 1e6, name = "Total", line = list(color = navy, width = 3)) %>%
      layout(xaxis = list(title = sprintf("Cut-off PD (cost-optimal: %.0f%%)", 100 * o$t), tickformat = ".0%"), yaxis = list(title = "NT$ millions"),
             shapes = list(list(type = "line", x0 = input$cut, x1 = input$cut, y0 = 0, y1 = 1, yref = "paper", line = list(dash = "dash", color = grey)))) %>% lay() })
  output$p_el <- renderPlotly(plot_ly(grades, x = ~grade, y = ~expected_loss / 1e6, type = "bar", name = "Expected", marker = list(color = unname(gcol[grades$grade]))) %>%
      add_trace(y = ~realised_loss / 1e6, type = "scatter", mode = "markers", name = "Realised", marker = list(color = navy, size = 10)) %>%
      layout(xaxis = list(title = "Risk grade"), yaxis = list(title = "NT$ millions")) %>% lay())
  output$t_grades <- renderDT(datatable(grades %>% transmute(Grade = grade, Customers = customers, `Avg PD` = pct(avg_pd), `Realised default` = pct(realised_default),
      `Exposure (NT$M)` = round(exposure / 1e6, 1), `Expected loss (NT$M)` = round(expected_loss / 1e6, 2), `Realised loss (NT$M)` = round(realised_loss / 1e6, 2)),
      options = list(dom = "t"), rownames = FALSE))

  applicant <- reactive({
    st <- c(input$a_p1, input$a_p2, input$a_p3, rep(0, 3))
    row <- data.frame(ID = 1, LIMIT_BAL = input$a_lim, SEX = ifelse(input$a_sex == "Male", 1, 2), EDUCATION = match(input$a_edu, EDU_LABS),
      MARRIAGE = match(input$a_mar, MAR_LABS), AGE = input$a_age, default = 0)
    for (k in 1:6) { row[[paste0("PAY_", k)]] <- st[k]; row[[paste0("BILL_AMT", k)]] <- input$a_bill; row[[paste0("PAY_AMT", k)]] <- input$a_pay }
    row$PAY_AMT1 <- input$a_last
    f <- add_features(row)
    mm <- model.matrix(delete.response(terms(MODEL_FORMULA)), f)
    b <- setNames(sc$coef, sc$term); contrib <- mm[1, names(b)] * b
    list(pd = 1 / (1 + exp(-sum(contrib))), contrib = contrib[names(contrib) != "(Intercept)"])
  })
  output$a_box <- renderUI({ pd <- applicant()$pd; g <- as.character(risk_grade(pd)); act <- c(A = "Approve", B = "Approve", C = "Approve with limit review", D = "Refer to manual review", E = "Decline")[g]
    div(class = "pdbox", style = paste0("background:", gcol[g]), div("Probability of default"), div(class = "big", pct(pd)), div(paste0("Risk grade ", g, " - ", act))) })
  output$a_drv <- renderPlotly({ cb <- applicant()$contrib; d <- data.frame(term = names(cb), v = as.numeric(cb)); d <- d[order(abs(d$v), decreasing = TRUE), ][1:8, ]; d <- d[order(d$v), ]
    d$term <- factor(d$term, levels = d$term)
    plot_ly(d, y = ~term, x = ~v, type = "bar", orientation = "h", marker = list(color = ~ifelse(v > 0, red, teal)), hovertemplate = "%{y}: %{x:.2f} log-odds<extra></extra>") %>%
      layout(xaxis = list(title = "Contribution to log-odds (right raises risk)"), yaxis = list(title = "")) %>% lay() })

  output$t_data <- renderDT(datatable(port %>% mutate(pd = round(pd, 3)), filter = "top", options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE))
  output$dl <- downloadHandler("credit_portfolio.csv", function(file) write.csv(port, file, row.names = FALSE))
}
shinyApp(ui, server)
