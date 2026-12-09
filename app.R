library(shiny)
library(ggplot2)
library(dplyr)

set.seed(42)
n <- 2000

category_levels <- c("Beauty", "Electronics", "Fashion", "Home & Kitchen", "Books")
segment_levels <- c("New", "Regular", "Premium")
region_levels <- c("North", "South", "East", "West", "Central")
payment_levels <- c("UPI", "Credit Card", "Debit Card", "COD", "Wallet")

all_days <- seq(as.Date("2025-01-01"), as.Date("2025-12-31"), by = "day")
day_weight <- ifelse(format(all_days, "%m") %in% c("10", "11"), 1.8, 1)

orders <- data.frame(
  order_date = sample(all_days, n, replace = TRUE, prob = day_weight),
  category = sample(c("Electronics", "Fashion", "Home & Kitchen", "Books", "Beauty"),
                    n, replace = TRUE, prob = c(0.24, 0.30, 0.19, 0.12, 0.15)),
  segment = sample(segment_levels, n, replace = TRUE, prob = c(0.40, 0.40, 0.20)),
  region = sample(region_levels, n, replace = TRUE),
  payment = sample(payment_levels, n, replace = TRUE, prob = c(0.32, 0.22, 0.18, 0.15, 0.13)),
  quantity = 1 + rpois(n, 1.6),
  discount_pct = sample(c(0, 5, 10, 15, 20, 30), n, replace = TRUE,
                        prob = c(0.25, 0.20, 0.20, 0.15, 0.10, 0.10)),
  stringsAsFactors = FALSE
)

price_per_item <- c("Electronics" = 2109, "Fashion" = 689, "Home & Kitchen" = 1048,
                    "Books" = 270, "Beauty" = 420)
segment_factor <- c("New" = 0.88, "Regular" = 0.96, "Premium" = 1.25)

orders$order_value <- round(
  unname(price_per_item[orders$category]) * unname(segment_factor[orders$segment]) *
    orders$quantity * (1 - orders$discount_pct / 100) * rlnorm(n, 0, 0.25))

region_mean <- c("North" = 3.6, "South" = 3.9, "East" = 5.15, "West" = 3.95, "Central" = 4.5)
orders$delivery_days <- pmax(1, round(rnorm(n, unname(region_mean[orders$region]), 1.5)))

orders$rating <- 3.85 - 0.255 * (orders$delivery_days - 4.25) + rnorm(n, 0, 0.95)
orders$rating <- pmin(5, pmax(1, round(orders$rating)))

return_logit <- -2.40 + 0.60 * (orders$category == "Fashion") +
  0.45 * (orders$payment == "COD") - 0.25 * (orders$rating - 4)
orders$returned <- ifelse(runif(n) < plogis(return_logit), "Yes", "No")

orders$category <- factor(orders$category, levels = category_levels)
orders$segment <- factor(orders$segment, levels = segment_levels)
orders$region <- factor(orders$region, levels = region_levels)
orders$payment <- factor(orders$payment, levels = payment_levels)
orders$month <- as.Date(format(orders$order_date, "%Y-%m-01"))

rs <- function(x) paste0("Rs ", format(round(x), big.mark = ",", scientific = FALSE))
commas <- function(x) format(x, big.mark = ",", scientific = FALSE)
fmt_p <- function(p) ifelse(p < 0.0001, "< 0.0001", sprintf("%.4f", p))

my_theme <- theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"), legend.position = "none")

numeric_choices <- c("Order value (Rs)" = "order_value",
                     "Delivery days" = "delivery_days",
                     "Rating" = "rating",
                     "Quantity" = "quantity")

group_choices <- c("Customer segment" = "segment", "Region" = "region",
                   "Category" = "category", "Payment method" = "payment")

label_of <- function(choices, value) names(choices)[choices == value]

ui <- fluidPage(
  titlePanel("E-Commerce Sales and Customer Behavior Analytics Dashboard"),
  sidebarLayout(
    sidebarPanel(
      width = 3,
      h4("Filters"),
      checkboxGroupInput("f_category", "Category",
                         choices = category_levels[c(2, 3, 4, 5, 1)],
                         selected = category_levels),
      checkboxGroupInput("f_region", "Region",
                         choices = region_levels, selected = region_levels),
      hr(),
      helpText("Filters apply to every tab except the regression model, which is",
               "always trained on all 2,000 orders.")
    ),
    mainPanel(
      width = 9,
      tabsetPanel(
        tabPanel("Overview",
                 br(),
                 h4("Key performance indicators"),
                 tableOutput("kpi_table"),
                 plotOutput("monthly_plot", height = "320px"),
                 plotOutput("category_plot", height = "320px")),

        tabPanel("Delivery, Ratings & Returns",
                 br(),
                 plotOutput("delivery_hist", height = "300px"),
                 plotOutput("rating_bar", height = "300px"),
                 plotOutput("rating_by_delivery", height = "300px"),
                 plotOutput("return_category", height = "300px"),
                 plotOutput("return_rating", height = "300px"),
                 h4("Statistical tests"),
                 verbatimTextOutput("delivery_tests")),

        tabPanel("Estimation & Claims",
                 br(),
                 h4("A. Estimating order value and expected sales"),
                 fluidRow(
                   column(4, selectInput("ci_group", "Show mean order value by",
                                         group_choices, selected = "payment")),
                   column(4, selectInput("conf", "Confidence level (%)",
                                         c(90, 95, 99), selected = 95)),
                   column(4, numericInput("n_orders", "Number of orders next month",
                                          value = 500, min = 1, step = 50))
                 ),
                 plotOutput("ci_plot", height = "320px"),
                 verbatimTextOutput("ci_text"),
                 hr(),
                 h4("B. Testing a business claim"),
                 fluidRow(
                   column(3, selectInput("claim_var", "Claim is about",
                                         c("Average order value (Rs)" = "order_value",
                                           "Average delivery time (days)" = "delivery_days",
                                           "Average rating" = "rating",
                                           "Return rate (%)" = "return_rate"))),
                   column(3, numericInput("claim_value", "Claimed value", value = 2500, step = 1)),
                   column(3, selectInput("claim_alt", "Alternative hypothesis (H1)",
                                         c("Not equal to the claim" = "two.sided",
                                           "Greater than the claim" = "greater",
                                           "Less than the claim" = "less"))),
                   column(3, sliderInput("alpha", "Significance level", min = 0.01, max = 0.10,
                                         value = 0.05, step = 0.01))
                 ),
                 verbatimTextOutput("claim_text"),
                 plotOutput("claim_plot", height = "280px")),

        tabPanel("Predict Order Value",
                 br(),
                 h4("Predict the value of a new order"),
                 fluidRow(
                   column(3, selectInput("p_category", "Category", category_levels, selected = "Electronics")),
                   column(3, selectInput("p_segment", "Customer segment", segment_levels, selected = "Premium")),
                   column(3, numericInput("p_quantity", "Quantity", value = 2, min = 1, max = 20)),
                   column(3, numericInput("p_discount", "Discount (%)", value = 10, min = 0, max = 50))
                 ),
                 verbatimTextOutput("prediction_text"),
                 h4("Model quality"),
                 tableOutput("model_stats"),
                 plotOutput("actual_vs_pred", height = "340px"),
                 h4("Regression summary"),
                 verbatimTextOutput("model_summary")),

        tabPanel("Segment Comparison",
                 br(),
                 fluidRow(
                   column(6, selectInput("seg_group", "Compare groups of", group_choices)),
                   column(6, selectInput("seg_var", "On the measure", numeric_choices,
                                         selected = "order_value"))
                 ),
                 plotOutput("seg_box", height = "340px"),
                 h4("Group summary"),
                 tableOutput("seg_table"),
                 h4("Statistical tests"),
                 verbatimTextOutput("seg_tests"))
      )
    )
  )
)

server <- function(input, output, session) {

  filtered <- reactive({
    validate(need(length(input$f_category) > 0 && length(input$f_region) > 0,
                  "Please select at least one category and one region."))
    d <- orders %>%
      filter(category %in% input$f_category, region %in% input$f_region)
    validate(need(nrow(d) >= 30, "Too few orders for this filter (need at least 30)."))
    d
  })

  output$kpi_table <- renderTable({
    d <- filtered()
    data.frame(
      Measure = c("Total sales", "Number of orders", "Average order value",
                  "Average delivery time", "Average rating", "Return rate"),
      Value = c(rs(sum(d$order_value)),
                commas(nrow(d)),
                rs(mean(d$order_value)),
                paste(round(mean(d$delivery_days), 2), "days"),
                paste(round(mean(d$rating), 2), "/ 5"),
                paste0(round(100 * mean(d$returned == "Yes"), 1), "%"))
    )
  }, striped = TRUE, spacing = "m", width = "60%")

  output$monthly_plot <- renderPlot({
    monthly <- filtered() %>%
      group_by(month) %>%
      summarise(sales = sum(order_value), .groups = "drop")

    ggplot(monthly, aes(x = month, y = sales)) +
      geom_line(color = "#2E86AB", linewidth = 1.1) +
      geom_point(color = "#2E86AB", size = 2.5) +
      scale_x_date(date_breaks = "1 month", date_labels = "%b") +
      scale_y_continuous(labels = commas) +
      labs(title = "Monthly Sales", x = "Month (2025)", y = "Sales (Rs)") +
      my_theme
  })

  output$category_plot <- renderPlot({
    cat_sales <- filtered() %>%
      group_by(category) %>%
      summarise(sales = sum(order_value), .groups = "drop")

    ggplot(cat_sales, aes(x = reorder(category, sales), y = sales, fill = category)) +
      geom_col() +
      coord_flip() +
      scale_y_continuous(labels = commas) +
      scale_fill_brewer(palette = "Set2") +
      labs(title = "Sales by Category", x = NULL, y = "Sales (Rs)") +
      my_theme
  })

  output$delivery_hist <- renderPlot({
    d <- filtered()
    ggplot(d, aes(x = delivery_days)) +
      geom_histogram(binwidth = 1, fill = "#8E5572", color = "white") +
      geom_vline(xintercept = mean(d$delivery_days), color = "red", linewidth = 1, linetype = "dashed") +
      annotate("text", x = mean(d$delivery_days), y = Inf, vjust = 2, hjust = -0.1,
               label = paste("Mean =", round(mean(d$delivery_days), 2), "days"), color = "red") +
      labs(title = "Delivery Time Distribution", x = "Delivery days", y = "Number of orders") +
      my_theme
  })

  output$rating_bar <- renderPlot({
    ggplot(filtered(), aes(x = factor(rating))) +
      geom_bar(fill = "#F6AE2D") +
      labs(title = "Customer Ratings", x = "Rating (stars)", y = "Number of orders") +
      my_theme
  })

  output$rating_by_delivery <- renderPlot({
    avg <- filtered() %>%
      group_by(delivery_days) %>%
      summarise(avg_rating = mean(rating), n = n(), .groups = "drop") %>%
      filter(n >= 5)

    ggplot(avg, aes(x = delivery_days, y = avg_rating)) +
      geom_line(color = "#F26419", linewidth = 1) +
      geom_point(color = "#F26419", size = 3) +
      labs(title = "Average Rating by Delivery Days",
           x = "Delivery days", y = "Average rating") +
      my_theme
  })

  output$return_category <- renderPlot({
    ret <- filtered() %>%
      group_by(category) %>%
      summarise(rate = 100 * mean(returned == "Yes"), .groups = "drop")

    ggplot(ret, aes(x = reorder(category, rate), y = rate, fill = category)) +
      geom_col() +
      geom_text(aes(label = paste0(round(rate, 1), "%")), hjust = -0.1) +
      coord_flip() +
      scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
      scale_fill_brewer(palette = "Set2") +
      labs(title = "Return Rate by Category", x = NULL, y = "Return rate (%)") +
      my_theme
  })

  output$return_rating <- renderPlot({
    ret <- filtered() %>%
      group_by(rating = factor(rating)) %>%
      summarise(rate = 100 * mean(returned == "Yes"), .groups = "drop")

    ggplot(ret, aes(x = rating, y = rate)) +
      geom_col(fill = "#C0392B") +
      geom_text(aes(label = paste0(round(rate, 1), "%")), vjust = -0.4) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
      labs(title = "Return Rate by Rating", x = "Rating (stars)", y = "Return rate (%)") +
      my_theme
  })

  output$delivery_tests <- renderPrint({
    d <- filtered()

    sp <- cor.test(d$delivery_days, d$rating, method = "spearman", exact = FALSE)
    cat("SPEARMAN CORRELATION: delivery days vs rating\n")
    cat("  rho =", round(unname(sp$estimate), 3), "  p-value:", fmt_p(sp$p.value), "\n")
    cat(if (sp$p.value < 0.05 && sp$estimate < 0)
      "  -> Slower delivery is linked with lower ratings.\n\n"
      else "  -> No significant negative relationship.\n\n")

    validate(need(length(unique(d$category)) > 1, "Select at least two categories for the chi-square test."))
    tab <- table(droplevels(d$category), d$returned)
    ch <- suppressWarnings(chisq.test(tab))
    cat("CHI-SQUARE TEST: returned vs category\n")
    cat("  chi-square =", round(unname(ch$statistic), 2), " df =", unname(ch$parameter),
        " p-value:", fmt_p(ch$p.value), "\n")
    cat(if (ch$p.value < 0.05) "  -> Return rates differ significantly between categories."
        else "  -> No significant difference in return rates between categories.")
  })

  output$ci_plot <- renderPlot({
    level <- as.numeric(input$conf) / 100
    g <- input$ci_group

    ci <- filtered() %>%
      group_by(group = .data[[g]]) %>%
      summarise(n = n(), mean = mean(order_value), se = sd(order_value) / sqrt(n()),
                .groups = "drop") %>%
      filter(n > 1) %>%
      mutate(margin = qt(1 - (1 - level) / 2, n - 1) * se,
             lower = mean - margin, upper = mean + margin)

    ggplot(ci, aes(x = reorder(group, mean), y = mean, color = group)) +
      geom_point(size = 4) +
      geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.25, linewidth = 1) +
      coord_flip() +
      scale_y_continuous(labels = commas) +
      scale_color_brewer(palette = "Set1") +
      labs(title = paste0("Mean Order Value by ", label_of(group_choices, g),
                          " (", input$conf, "% confidence intervals)"),
           x = NULL, y = "Mean order value (Rs)") +
      my_theme
  })

  output$ci_text <- renderPrint({
    x <- filtered()$order_value
    level <- as.numeric(input$conf) / 100
    ci <- t.test(x, conf.level = level)$conf.int
    N <- input$n_orders

    cat(input$conf, "% confidence interval for the mean order value: ",
        rs(ci[1]), " to ", rs(ci[2]), "  (sample mean ", rs(mean(x)), ")\n\n", sep = "")
    cat("Expected sales for ", commas(N), " orders: about ", rs(mean(x) * N),
        "\n  (", input$conf, "% range: ", rs(ci[1] * N), " to ", rs(ci[2] * N), ")", sep = "")
  })

  observeEvent(input$claim_var, {
    updateNumericInput(session, "claim_value",
                       value = switch(input$claim_var,
                                      order_value = 2500, delivery_days = 4,
                                      rating = 4, return_rate = 10))
  })

  claim_result <- reactive({
    d <- filtered()
    mu0 <- input$claim_value
    alt <- input$claim_alt
    req(!is.na(mu0))

    if (input$claim_var == "return_rate") {
      validate(need(mu0 > 0 && mu0 < 100, "A claimed return rate must be between 0 and 100."))
      test <- prop.test(sum(d$returned == "Yes"), nrow(d), p = mu0 / 100,
                        alternative = alt, correct = FALSE)
      observed <- 100 * mean(d$returned == "Yes")
    } else {
      test <- t.test(d[[input$claim_var]], mu = mu0, alternative = alt)
      observed <- mean(d[[input$claim_var]])
    }
    list(test = test, observed = observed, mu0 = mu0, alt = alt)
  })

  output$claim_text <- renderPrint({
    r <- claim_result()
    symbol <- switch(r$alt, two.sided = "!=", greater = ">", less = "<")
    what <- label_of(c("Average order value" = "order_value",
                       "Average delivery time" = "delivery_days",
                       "Average rating" = "rating",
                       "Return rate" = "return_rate"), input$claim_var)

    cat("H0:", what, "=", r$mu0, "\n")
    cat("H1:", what, symbol, r$mu0, "\n")
    cat("Observed value:", round(r$observed, 3), "\n\n")
    print(r$test)

    p <- r$test$p.value
    cat("\nDECISION at alpha =", input$alpha, "\n")
    if (p < input$alpha) {
      cat("p-value", fmt_p(p), "< alpha: REJECT H0. The data do not support the claim.")
    } else {
      cat("p-value", fmt_p(p), ">= alpha: DO NOT REJECT H0. The data are consistent with the claim.")
    }
  })

  output$claim_plot <- renderPlot({
    r <- claim_result()

    if (input$claim_var == "return_rate") {
      df <- data.frame(what = c("Claimed", "Observed"), value = c(r$mu0, r$observed))
      ggplot(df, aes(x = what, y = value, fill = what)) +
        geom_col(width = 0.5) +
        geom_text(aes(label = paste0(round(value, 1), "%")), vjust = -0.4) +
        scale_fill_manual(values = c("Claimed" = "#C0392B", "Observed" = "#2E86AB")) +
        scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
        labs(title = "Claimed vs Observed Return Rate", x = NULL, y = "Return rate (%)") +
        my_theme
    } else {
      ggplot(filtered(), aes(x = .data[[input$claim_var]])) +
        geom_histogram(bins = 30, fill = "grey80", color = "white") +
        geom_vline(xintercept = r$mu0, color = "#C0392B", linewidth = 1.1) +
        geom_vline(xintercept = r$observed, color = "#2E86AB", linewidth = 1.1) +
        labs(title = "Claimed value (red) vs observed average (blue)",
             x = NULL, y = "Number of orders") +
        my_theme
    }
  })

  model <- lm(order_value ~ category + segment + quantity + discount_pct, data = orders)

  output$prediction_text <- renderPrint({
    new_order <- data.frame(
      category = factor(input$p_category, levels = category_levels),
      segment = factor(input$p_segment, levels = segment_levels),
      quantity = input$p_quantity,
      discount_pct = input$p_discount
    )

    pr <- predict(model, new_order, interval = "prediction", level = 0.95)
    cat("Predicted order value:", rs(pr[1, "fit"]), "\n")
    cat("95% prediction interval:", rs(pr[1, "lwr"]), "to", rs(pr[1, "upr"]), "\n")
    if (pr[1, "fit"] < 0) cat("(Note: very small orders can give a negative prediction - a model limitation.)")
  })

  output$model_stats <- renderTable({
    s <- summary(model)
    data.frame(Measure = c("Adjusted R-squared", "Residual standard error (Rs)", "Orders used"),
               Value = c(round(s$adj.r.squared, 3), commas(round(s$sigma)), commas(nrow(orders))))
  }, striped = TRUE, width = "50%")

  output$actual_vs_pred <- renderPlot({
    df <- data.frame(actual = orders$order_value, predicted = fitted(model))
    ggplot(df, aes(x = actual, y = predicted)) +
      geom_point(alpha = 0.35, color = "#2E86AB") +
      geom_abline(slope = 1, intercept = 0, color = "red", linetype = "dashed", linewidth = 1) +
      scale_x_continuous(labels = commas) +
      scale_y_continuous(labels = commas) +
      labs(title = "Actual vs Predicted Order Value",
           subtitle = "Points close to the red line = accurate predictions",
           x = "Actual order value (Rs)", y = "Predicted order value (Rs)") +
      my_theme
  })

  output$model_summary <- renderPrint({
    summary(model)
  })

  seg_data <- reactive({
    d <- filtered()
    out <- data.frame(group = droplevels(d[[input$seg_group]]),
                      value = d[[input$seg_var]],
                      returned = d$returned)
    validate(need(nlevels(out$group) >= 2,
                  "Keep at least two groups selected in the sidebar to compare them."))
    out
  })

  output$seg_box <- renderPlot({
    ggplot(seg_data(), aes(x = group, y = value, fill = group)) +
      geom_boxplot(alpha = 0.8) +
      stat_summary(fun = mean, geom = "point", shape = 23, size = 3.5, fill = "white") +
      scale_fill_brewer(palette = "Set2") +
      labs(title = paste(label_of(numeric_choices, input$seg_var), "by",
                         label_of(group_choices, input$seg_group)),
           subtitle = "White diamond = group mean",
           x = NULL, y = label_of(numeric_choices, input$seg_var)) +
      my_theme
  })

  output$seg_table <- renderTable({
    seg_data() %>%
      group_by(Group = as.character(group)) %>%
      summarise(Orders = n(),
                Mean = round(mean(value), 2),
                Median = round(median(value), 2),
                SD = round(sd(value), 2),
                `Return rate (%)` = round(100 * mean(returned == "Yes"), 1),
                .groups = "drop")
  }, striped = TRUE)

  output$seg_tests <- renderPrint({
    d <- seg_data()
    fit <- aov(value ~ group, data = d)
    an <- summary(fit)[[1]]

    cat("ONE-WAY ANOVA (do the group means differ?)\n")
    cat("  F =", round(an[1, "F value"], 2),
        " df =", an[1, "Df"], "and", an[2, "Df"],
        " p-value:", fmt_p(an[1, "Pr(>F)"]), "\n\n")

    kw <- kruskal.test(value ~ group, data = d)
    cat("KRUSKAL-WALLIS (does not assume normal data)\n")
    cat("  chi-square =", round(unname(kw$statistic), 2),
        " p-value:", fmt_p(kw$p.value), "\n\n")

    ch <- suppressWarnings(chisq.test(table(d$group, d$returned)))
    cat("CHI-SQUARE (returned vs group)\n")
    cat("  chi-square =", round(unname(ch$statistic), 2), " df =", unname(ch$parameter),
        " p-value:", fmt_p(ch$p.value), "\n\n")

    cat("TUKEY HSD (which pairs differ?)\n")
    print(round(TukeyHSD(fit)$group, 4))
  })
}

shinyApp(ui = ui, server = server)
