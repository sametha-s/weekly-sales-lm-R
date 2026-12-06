# -------------------------------------------------------------------
# STS4407 Tutorial 3
# Name: Sametha Sivalingam
# Matrix No: SA00280
# -------------------------------------------------------------------

# ----- Required Libraries ------------------------------------------
library(ggplot2)

# ----- Study Dataset -----------------------------------------------
# Variables : Meaning
# store_id / store_name : Branch ID (S01-32) and branch label
# weekly_sales : Weekly sales revenue in (RM1K)
# advertising : Weekly advertising expenditure in RM100
# customer_visits : Number of customer visits during the week

# ----- Screening Conventions  --------------------------------------
# abs(rstudent) > 2
# leverage > 2p/n
# Cook's distance > 4/n
# -------------------------------------------------------------------

sales <- read.csv("data/STS4407_Tutorial3_Sales.csv")

# ----- Question 1(a) -----

# Check the number of records and missing values
colSums(is.na(sales)) # 0 missing values in any of the columns
nrow(sales)
length(unique(sales$store_id)) # 32 unique ID's

# For weekly_sales, calculate Q1, Q3 using quantile(type = 7)
q1 <- quantile(sales$weekly_sales, type = 7, 0.25) # 44.9425
q3 <- quantile(sales$weekly_sales, type = 7, 0.75) # 55.9725

# IQR of weekly_sales
iqr <- q3 - q1 # 11.03

# Lower/Upper Fences of weekly_sales
lower_fence <- q1 - (1.5 * iqr) # 28.3975
upper_fence <- q3 + (1.5 * iqr) # 72.5175

sales$store_id[sales$weekly_sales < lower_fence] # S32 is outside of the lower fence
sales$store_id[sales$weekly_sales > upper_fence] # S30 is beyond the upper fence

# Boxplot of weekly_sales
ggplot(sales, aes(x = "", y = weekly_sales)) +
  geom_boxplot(
    width = 0.3,
    fill = "#B8D8E8",
    colour = "#245570",
    linewidth = 0.7,
    outlier.colour = "#C0392B",
    outlier.size = 2.5
  ) +
  labs(
    title = "Distribution of Weekly Sales",
    x = NULL,
    y = "Weekly sales revenue (RM1,000)"
  ) +
  theme_classic(base_size = 12) 
boxplot.stats(sales$weekly_sales)$out

# Why a flag is not by itself a reason to delete a record

# ----- Question 1(b) -----

# Fit M1: weekly_sales ~ advertising
M1 <- lm(weekly_sales ~ advertising, data = sales)
summary(M1)

# Equation
# Weekly Sales = 21.1136 + 0.6979(advertising)

# R-squared: 0.6229
# Residual standard error: 7.122

# Weekly_sales vs Advertising scatterplot with fitted line
ggplot(sales, aes(x = advertising, y = weekly_sales)) +
  geom_point(color = "steelblue") +
  geom_smooth(method = "lm", formula = y ~ x,
    se = FALSE, color = "red") +
  labs(
    title = "Weekly Sales vs Advertising",
    x = "Advertising",
    y = "Weekly Sales"
  ) +
  theme_minimal()

# ----- Question 1(c) -----

# M1 Standardised Residual vs fitted plot
diagnostics_M1 <- data.frame(
  fitted = fitted(M1),
  std_residual = rstandard(M1)
)

ggplot(diagnostics_M1, aes(x = fitted, y = std_residual)) +
  geom_hline(
    yintercept = 0,
    colour = "grey40",
    linetype = "dashed"
  ) +
  geom_hline(
    yintercept = c(-2, 2),
    colour = "grey70",
    linetype = "dotted"
  )  +
  geom_point(
    colour = "#245570",
    size = 2.5,
    alpha = 0.8
  ) +
  geom_smooth(
    method = "loess",
    formula = y ~ x,
    se = FALSE,
    colour = "#C0392B",
    linewidth = 0.7
  ) +
  labs(
    title = "Standardised Residuals vs Fitted Values",
    x = "Fitted weekly sales revenue (RM1,000)",
    y = "Standardised residuals"
  ) +
  theme_classic(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold")
  )

# Normal Q-Q Plot
qq_data <- data.frame(
  std_residual = rstandard(M1)
)

ggplot(qq_data, aes(sample = std_residual)) +
  stat_qq(
    colour = "#245570",
    size = 2.5,
    alpha = 0.8
  ) +
  stat_qq_line(
    colour = "#C0392B",
    linewidth = 0.7,
    linetype = "dashed"
  ) +
  labs(
    title = "Normal Q-Q Plot of M1",
    x = "Theoretical Normal Quantiles",
    y = "Standardised Residuals"
  ) +
  theme_minimal()

# ----- Question 2(a) -----


# produce a table giving ID, name and signed studentised residual for every flagged branch

# use rstudent(M1) and flag abs(rstudent) > 2
rstudent_m1 <- rstudent(M1)
flag_rstudent <- sales$store_id[abs(rstudent_m1) > 2] # S29, S31, S32

# table giving ID, name and signed studentised residual for every flagged branch
flag_rst_table <- data.frame(
  "Store ID" = sales$store_id[abs(rstudent_m1) > 2],
  "Store Name" = sales$store_name[abs(rstudent_m1) > 2],
  "Studentised Residual" = rstudent_m1[abs(rstudent_m1) > 2]
)
flag_rst_table # print table in console

# Branch 29 (S29) has the largest absolute externally studentised residual, with a 
# value of 4.475580. Its positive sign indicates that observed weekly sales exceed 
# the value predicted by M1, meaning the model underpredicts the weekly sales. 
# This observation is therefore flagged as a potential outlier in the response, 
# conditional on advertising expenditure.

# ----- Question 2(b) -----

# calculate