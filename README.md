E-Commerce Sales and Customer Behavior Analytics Dashboard

An interactive data analytics dashboard developed using R, RStudio and Shiny to analyse e-commerce sales performance and customer behaviour.

Project Overview

This project analyses 2,000 simulated e-commerce orders from January to December 2025. It provides insights into sales trends, customer segments, delivery performance, customer ratings, product returns and order value prediction.

Dashboard Features

1. Overview

- Total sales and number of orders.
- Average order value.
- Average delivery time and customer rating.
- Monthly sales trends.
- Category-wise sales analysis.

2. Delivery, Ratings & Returns

- Delivery time distribution.
- Customer rating analysis.
- Relationship between delivery time and ratings.
- Category-wise return rates.
- Statistical analysis of returns.

3. Estimation & Claims

- Confidence interval estimation.
- Expected sales estimation.
- Business claim testing.
- Hypothesis testing with adjustable significance levels.

4. Predict Order Value

- Order value prediction.
- Multiple Linear Regression.
- Actual vs Predicted comparison.
- Model performance analysis.

5. Segment Comparison

- Customer segment comparison.
- Region, category and payment method analysis.
- Box plots and group summaries.
- ANOVA, Tukey HSD and Kruskal-Wallis tests.

Technologies & Libraries

- R Programming
- RStudio
- Shiny
- ggplot2
- dplyr
- Base R statistical functions

Statistical Techniques

- One-sample t-test
- Proportion test
- Chi-square test
- ANOVA
- Tukey HSD
- Kruskal-Wallis test
- Spearman correlation
- Multiple Linear Regression
- Confidence Intervals

Dataset

The project uses 2,000 simulated e-commerce orders generated in R with a fixed random seed ("set.seed(42)").

The dataset includes order dates, product categories, customer segments, regions, payment methods, order values, quantities, discounts, delivery days, ratings and return status.

Installation

Install the required R packages:

install.packages(c("shiny", "ggplot2", "dplyr"))

Run the Application

Open the project in RStudio and run:

shiny::runApp()

Alternatively, open "app.R" and click the Run App button.

Key Results

- Total Sales: Rs 47,80,217
- Total Orders: 2,000
- Average Order Value: Rs 2,390
- Average Customer Rating: 3.78/5
- Return Rate: 11.5%
- Regression Adjusted R-squared: 0.711

Project Objective

To demonstrate the application of statistical analysis, data visualization and interactive dashboard development for understanding e-commerce business performance and supporting data-driven decision-making.
