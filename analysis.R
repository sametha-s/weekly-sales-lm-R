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

boxplot(sales$weekly_sales, main = "Boxplot of Weekly Sales", 
  ylab = "Weekly Sales Revenue (RM1000)", 
  col = "lightblue" )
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
