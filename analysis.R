# -------------------------------------------------------------------
# STS4407 Tutorial 3
# Name: Sametha Sivalingam
# Matrix No: SA00280
# -------------------------------------------------------------------
# FIXME add variable names to plots and save them to an output folder
# ----- Required Libraries ------------------------------------------
# install.packages("ggplot2")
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

# ----- Question 1(a) -----------------------------------------------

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

# TODO Why a flag is not by itself a reason to delete a record
# --------------------------------------------------------------------

# ----- Question 1(b) -----------------------------------------------

# Fit M1: weekly_sales ~ advertising
M1 <- lm(weekly_sales ~ advertising, data = sales)
summary(M1)

# Regression Equation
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

# ----- Question 1(c) -------------------------------------------------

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

# ---------------------------------------------------------------------

# ----- Question 2(a) -------------------------------------------------

# use rstudent(M1) and flag abs(rstudent) > 2
rstudent_m1 <- rstudent(M1)
flag_rstudent <- sales$store_id[abs(rstudent_m1) > 2] # S29, S31, S32

# table giving ID, name and signed studentised residual for every flagged branch
flag_rst_table <- data.frame(
  "Store ID" = sales$store_id[abs(rstudent_m1) > 2],
  "Store Name" = sales$store_name[abs(rstudent_m1) > 2],
  "Studentised Residual" = c(rstudent_m1[sales$store_id == "S29"], 
    rstudent_m1[sales$store_id == "S31"], rstudent_m1[sales$store_id == "S32"])
)
flag_rst_table # print table in console

# Branch 29 (S29) has the largest absolute externally studentised residual, with a 
# value of 4.475580. Its positive sign indicates that observed weekly sales exceed 
# the value predicted by M1, meaning the model underpredicts the weekly sales. 
# This observation is therefore flagged as a potential outlier in the response, 
# conditional on advertising expenditure.

# -----------------------------------------------------------------------------

# ----- Question 2(b) ----------------------------------------------------------

# calculate p, n and the cutoff 2p/n
p <- M1$rank
n <- nobs(M1)
cutoff_leverage_m1 <- 2 * (p / n)

# use hatvalues(M1) to list all branches above the cutoff, with their leverage values
h <- hatvalues(M1)
sales$store_id[h > cutoff_leverage_m1] # S26, S30, S31, S32

print("Branches above the cutoff: ")
data.frame(
  "Store ID" = sales$store_id[h > cutoff_leverage_m1],
  "Store Name" = sales$store_name[h > cutoff_leverage_m1],
  "Leverage" = c(
    h[sales$store_id == "S26"], h[sales$store_id == "S30"],
    h[sales$store_id == "S31"], h[sales$store_id == "S32"]
  )
)

# TODO explain why high leverage is not the same as a large residual or guaranteed influence.

# ---------------------------------------------------------------------------------

# ----- Question 2(c) -------------------------------------------------------------

# Calculate cooks.distance(M1) and the cutoff 4/n
cook_m1 <- cooks.distance(M1)
cutoff_cook_m1 <- 4 / n

# List all branches above the cutoff.
sales$store_id[cook_m1 > cutoff_cook_m1] # S29, S31, S32

# For the three largest Cook values, give ID, name, Cook value, 
# externally studentised residual and leverage.
cook_m1_sorted <- sort(cook_m1, decreasing = TRUE)
cook_m1_largest <- head(cook_m1_sorted, 3)

idx <- match(names(cook_m1_largest), rownames(sales))
sales$store_id[idx] # S31, S32, S29

cook_m1_table <- data.frame(
  "Store ID" = sales$store_id[idx],
  "Store Name" = sales$store_name[idx],
  "Cook's Distance" = cook_m1[idx],
  "Studentised Residual" = rstudent_m1[idx],
  "Leverage" = h[idx]
)
cook_m1_table

# TODO Add three separate yes/no screening column using the stated residual, leverage and Cook cutoffs.
# TODO Identify the branch with the greatest Cook value.

# ------------------------------------------------------------------------------------

# ----- Question 3(a) ----------------------------------------------------------------

# TODO Omit only the branch with the greatest M1 Cook value, and refit weekly_sales ~ advertising.
# TODO Compare full-data and omitted-case advertising estimates, their standard errors and 95% confidence intervals in one table.
# TODO Calculate omitted minus full slope and state whether its direction changes.

# ------------------------------------------------------------------------------------

# ----- Question 3(b) ----------------------------------------------------------------
# TODO At advertising = 25, 35 and 45 (RM 100), calculate fitted mean weekly_sales from full M1 and the Q3(a) refit.
# TODO For each weight, calculate difference = omitted-case prediction - full prediction 
# TODO For each weight, calculate percentage change = 100 x difference / abs(full prediction).
# TODO Identify where the largest absolute percentage change occurs.

# ------------------------------------------------------------------------------------

# ----- Question 3(c) ----------------------------------------------------------------

# TODO Fit M2: weekly_sales ~ advertising + customer_visits using all 32 branches.
# TODO Report the equation and interpret the advertising coefficient holding customer_visits fixed. 
# TODO Create M2 residual and Q-Q plots
# TODO Recalculate p, 2p/n and 4/n
# TODO find the greatest Cook value and report that branch's externally studentised residual and leverage.
# TODO Apply the new leverage cutoff, and compare its classification with M1.

# ------------------------------------------------------------------------------------

# ----- Question 3(d) -------------------------------------------------------------------

# TODO Omit only the branch with the greatest M2 Cook value, and refit
# TODO Calculate full and omitted-case advertising and customer_visits estimates, 
# TODO and the omitted-minus-full change in each.
# TODO At advertising = 35 and customer_visits = 150, calculate both fitted mean weekly_sales values, their difference and percentage change using the Q3(b) formula
# TODO State whether either coefficient changes sign
# TODO Explain why this data-selected omission does not establish that the branch is erroneous.
# ------------------------------------------------------------------------------------