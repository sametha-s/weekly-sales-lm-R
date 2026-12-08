# -------------------------------------------------------------------
# STS4407 Tutorial 3
# Name: Sametha Sivalingam
# Matrix No: SA00280
# -------------------------------------------------------------------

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

# ----- Create output folder ----------------------------------------
dir.create("output", showWarnings = FALSE)
# -------------------------------------------------------------------

# ----- Read dataset csv --------------------------------------------
sales <- read.csv("data/STS4407_Tutorial3_Sales.csv")
# -------------------------------------------------------------------

# ----- Question 1(a) -----------------------------------------------

# -- Check the number of records and missing values
colSums(is.na(sales)) # 0 missing values in any of the columns
nrow(sales)
length(unique(sales$store_id)) # 32 unique ID's

# -- For weekly_sales, calculate Q1, Q3 using quantile(type = 7)
q1 <- quantile(sales$weekly_sales, type = 7, 0.25) # 44.9425
q3 <- quantile(sales$weekly_sales, type = 7, 0.75) # 55.9725

# -- IQR of weekly_sales
iqr <- q3 - q1 # 11.03

# -- Lower/Upper Fences of weekly_sales
lower_fence <- q1 - (1.5 * iqr) # 28.3975
upper_fence <- q3 + (1.5 * iqr) # 72.5175

sales$store_id[sales$weekly_sales < lower_fence] # S32 is outside of the lower fence
sales$store_id[sales$weekly_sales > upper_fence] # S30 is beyond the upper fence

# -- Boxplot of weekly_sales
sales_boxplot <- ggplot(sales, aes(x = "", y = weekly_sales)) +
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

ggsave("output/sales_boxplot.png", plot = sales_boxplot)

boxplot.stats(sales$weekly_sales)$out

# -- Why a flag is not by itself a reason to delete a record
# boxplot.stats() flags any value beyond 1.5 x IQR from the quartiles
# (Tukey's fences). That rule is a convention for drawing the plot.
# It is not a test of whether a value is wrong. A flagged week can be:
#   - a real, valid observation: a festive season (Hari Raya, CNY,
#     Deepavali), a promotion, a store opening, or a closure or stock-out
#     that pulled sales down;
#   - an error: a typo, a unit mix-up (RM vs RM1,000), a duplicated or
#     partial week, or a data-entry fault.
# Only the second kind is a reason to correct or remove the record, and
# that has to be shown from the context (source records, calendar,
# business notes), not from the boxplot.
#
# Deleting real extremes would:
#   - understate the variability and the risk in weekly sales;
#   - bias the mean and any model fitted later, and hide exactly the
#     weeks the business most needs to understand;
#   - make the result depend on an arbitrary cut-off (1.5 x IQR will
#     flag some values in almost any skewed or large sample);
#   - be undocumented data manipulation if done silently.
# --------------------------------------------------------------------

# ----- Question 1(b) -----------------------------------------------

# -- Fit M1: weekly_sales ~ advertising
M1 <- lm(weekly_sales ~ advertising, data = sales)
summary(M1)

# -- Regression Equation
# Weekly Sales = 21.1136 + 0.6979(advertising)

# -- R-squared: 0.6229
# -- Residual standard error: 7.122

# -- Weekly_sales vs Advertising scatterplot with fitted line
sales_advert_scatter <- ggplot(sales, aes(x = advertising, y = weekly_sales)) +
  geom_point(color = "steelblue") +
  geom_smooth(method = "lm", formula = y ~ x,
    se = FALSE, color = "red") +
  labs(
    title = "Weekly Sales vs Advertising",
    x = "Advertising",
    y = "Weekly Sales"
  ) +
  theme_minimal()

ggsave("output/sales_advert_scatter.png", plot = sales_advert_scatter)

# ----- Question 1(c) -------------------------------------------------

# -- M1 Standardised Residual vs fitted plot
diagnostics_M1 <- data.frame(
  fitted = fitted(M1),
  std_residual = rstandard(M1)
)

diagnostics_M1_plot <- ggplot(diagnostics_M1, aes(x = fitted, y = std_residual)) +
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

ggsave("output/diagnostics_m1_plot.png", plot = diagnostics_M1_plot)

# -- Normal Q-Q Plot
qq_data <- data.frame(
  std_residual = rstandard(M1)
)

qq_m1 <- ggplot(qq_data, aes(sample = std_residual)) +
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

ggsave("output/qq_m1.png", plot = qq_m1)

# ---------------------------------------------------------------------

# ----- Question 2(a) -------------------------------------------------

# -- use rstudent(M1) and flag abs(rstudent) > 2
rstudent_m1 <- rstudent(M1)
flag_rstudent <- sales$store_id[abs(rstudent_m1) > 2] # S29, S31, S32

# -- table giving ID, name and signed studentised residual for every flagged branch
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

# -- calculate p, n and the cutoff 2p/n
p <- M1$rank
n <- nobs(M1)
cutoff_leverage_m1 <- 2 * (p / n)

# -- use hatvalues(M1) to list all branches above the cutoff, with their leverage values
h <- hatvalues(M1)
sales$store_id[h > cutoff_leverage_m1] # S26, S30, S31, S32


leverage_cutoff_table <- data.frame(
  "Store ID" = sales$store_id[h > cutoff_leverage_m1],
  "Store Name" = sales$store_name[h > cutoff_leverage_m1],
  "Leverage" = c(
    h[sales$store_id == "S26"], h[sales$store_id == "S30"],
    h[sales$store_id == "S31"], h[sales$store_id == "S32"]
  ),
  check.names = FALSE
)
print("Branches above the cutoff: ")
leverage_cutoff_table # print table in console

# ---------------------------------------------------------------------------------

# ----- Question 2(c) -------------------------------------------------------------

# -- Calculate cooks.distance(M1) and the cutoff 4/n
cook_m1 <- cooks.distance(M1)
cutoff_cook_m1 <- 4 / n

# -- List all branches above the cutoff.
sales$store_id[cook_m1 > cutoff_cook_m1] # S29, S31, S32

# -- For the three largest Cook values, give ID, name, Cook value, 
# -- externally studentised residual and leverage.
cook_m1_sorted <- sort(cook_m1, decreasing = TRUE)
cook_m1_largest <- head(cook_m1_sorted, 3)

idx <- match(names(cook_m1_largest), rownames(sales))
sales$store_id[idx] # S31, S32, S29

cook_m1_table <- data.frame(
  "Store ID" = sales$store_id[idx],
  "Store Name" = sales$store_name[idx],
  "Cook's Distance" = cook_m1[idx],
  "Studentised Residual" = rstudent_m1[idx],
  "Leverage" = h[idx],
  check.names = FALSE,
  row.names = NULL
)
cook_m1_table

# -- Add three separate yes/no screening column using the stated residual, leverage and Cook cutoffs.
cook_m1_table["RStudent > cutoff"] <- ifelse(
  abs(cook_m1_table$`Studentised Residual`) > 2,
  "yes",
  "no"
)
cook_m1_table["Leverage > cutoff"] <- ifelse(
  cook_m1_table$Leverage > cutoff_leverage_m1, 
  "yes", 
  "no")

cook_m1_table["Cook's Distance > cutoff"] <- ifelse(
  cook_m1_table$`Cook's Distance` > cutoff_cook_m1, 
  "yes", 
  "no")

cook_m1_table # print updated table to console

# -- Identify the branch with the greatest Cook value.
# Branch 31 (S31) has the greatest Cook Value

# ------------------------------------------------------------------------------------

# ----- Question 3(a) ----------------------------------------------------------------

# -- Omit only the branch with the greatest M1 Cook value, and refit weekly_sales ~ advertising.
sales_omit <- sales[sales$store_id != "S31", ]
M1_refit <- lm(weekly_sales ~ advertising, data = sales_omit)


# -- Compare full-data and omitted-case advertising estimates, 
# -- their standard errors and 95% confidence intervals in one table.

ci_full <- confint(M1, "advertising", level = 0.95)
ci_refit <- confint(M1_refit, "advertising", level = 0.95)

model_comparison_m1 <- data.frame(
  "Model" = c("Full-Data", "Omitted-Case"),
  "Intercept" = c(
    coef(M1)[1], coef(M1_refit)[1]
  ),
  "Advertising Coef" = c(
    coef(M1)[2], coef(M1_refit)[2]
  ),
  "Standard Error" = c(
    summary(M1)$coefficients["advertising", "Std. Error"],
    summary(M1_refit)$coefficients["advertising", "Std. Error"]
  ),
    "95% CI Lower" = c(
    ci_full[1, 1],
    ci_refit[1, 1]
  ),
  "95% CI Upper" = c(
    ci_full[1, 2],
    ci_refit[1, 2]
  ),
  check.names = FALSE,
  row.names = NULL
)
model_comparison_m1

# -- Calculate omitted minus full slope and state whether its direction changes.

# Manually 
# omitted_slope <- cov(sales_omit$advertising, sales_omit$weekly_sales) / var(sales_omit$advertising) # 0.8532805
# full_slope <- cov(sales$advertising, sales$weekly_sales) / var(sales$advertising) # 0.6979

omitted_slope <- coef(M1_refit)[2] # 0.8532805
full_slope <- coef(M1)[2] # 0.6979

# omitted_slope - full_slope
diff_slope <- omitted_slope - full_slope # 0.1553525
diff_slope

# State if its direction changes

# ------------------------------------------------------------------------------------

# ----- Question 3(b) ----------------------------------------------------------------

# -- At advertising = 25, 35 and 45 (RM 100), 
# -- calculate fitted mean weekly_sales from full M1 and the M1_refit
new_advertising <- data.frame(advertising = c(25, 35, 45))

# Full-Data Model Predictions for new weights
fitted_vals_full <- predict(M1, newdata = new_advertising)

# Omitted-Data Model Predictions for new weights
fitted_vals_omitted <- predict(M1_refit, newdata = new_advertising)

new_advertising["Full Model Fitted Values"] <- fitted_vals_full 
new_advertising["Omitted Model Fitted Values"] <- fitted_vals_omitted 

# For each weight, calculate difference = omitted-case prediction - full prediction 
new_advertising["Difference in Fitted Values"] = fitted_vals_omitted - fitted_vals_full

# For each weight, calculate percentage change = 100 x difference / abs(full prediction).
new_advertising["Percentage Change"] <- (100 * new_advertising$`Difference in Fitted Values`) / abs(fitted_vals_full)
new_advertising["Abs Percentage Change"] <- abs(new_advertising$`Percentage Change`)

# -- Identify where the largest absolute percentage change occurs.
new_advertising 
# The largest absolute percentage change occurs with the advertising weight of 25 (RM2500) 
# where the absolute percentage change is equal to approx. 4.11%

# ------------------------------------------------------------------------------------

# ----- Question 3(c) ----------------------------------------------------------------

# -- Fit M2: weekly_sales ~ advertising + customer_visits using all 32 branches.
M2 <- lm(weekly_sales ~ advertising + customer_visits, data = sales)

# -- Report the equation and interpret the advertising coefficient holding customer_visits fixed. 
coef(M2)
# Regression equation of M2: Weekly Sales = 12.47 + 0.47(advertising) + 0.11(customer visits)

# Holding customer visits fixed, each additional RM100 in weekly advertising expenditure is associated with
# an increase of approximately RM470 in predicted weekly sales revenue, on average. This is smaller than the M1
# estimate (about RM698), which suggests that part of the association between advertising and sales in M1 was shared
# with customer visits. Since advertising may raise sales partly by bringing in more customers, this coefficient
# describes the association with sales beyond what customer visits account for. It is not the total effect of
# advertising, and like M1, it is an association rather than a causal effect.

# -- Create M2 residual and Q-Q plots
m2_diag <- data.frame(
  fitted    = fitted(M2),
  std_resid = rstandard(M2)
)

m2_resid_plot <- ggplot(m2_diag, aes(x = fitted, y = std_resid)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey40") +
  geom_hline(yintercept = c(-2, 2), linetype = "dotted", colour = "grey60") +
  geom_point(colour = "#245570", size = 2.5, alpha = 0.85) +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE, colour = "#C0392B") +
  labs(
    title = "M2: Standardised Residuals vs Fitted Values",
    x = "Fitted weekly sales revenue (RM1,000)",
    y = "Standardised residuals"
  ) +
  theme_minimal(base_size = 12)

ggsave("output/m2_resid_plot.png", plot = m2_resid_plot)

m2_qq_plot <- ggplot(m2_diag, aes(sample = std_resid)) +
  stat_qq(colour = "#245570", size = 2.5) +
  stat_qq_line(colour = "#C0392B") +
  labs(
    title = "M2: Normal Q-Q Plot of Standardised Residuals",
    x = "Theoretical quantiles",
    y = "Standardised residuals"
  ) +
  theme_minimal(base_size = 12)

ggsave("output/m2_qq_plot.png", plot = m2_qq_plot)
m2_resid_plot
m2_qq_plot

# -- Recalculate p, 2p/n and 4/n
p_M2 <- M2$rank
n_M2 <- nobs(M2)
leverage_cutoff_m2 <- 2 * (p_M2 / n_M2) # 0.125
cook_cutoff_m2 <- 4 / n_M2 # 0.125

# find the greatest Cook value and report that branch's externally studentised residual and leverage.
cook_m2 <- cooks.distance(M2)
max_cook_idx <- which.max(cook_m2)

max_cook_table <- data.frame(
  "Store ID"   = sales$store_id[max_cook_idx],
  "Store Name" = sales$store_name[max_cook_idx],
  "Cook's Distance" = round(cook_m2[max_cook_idx], 4),
  "Externally Studentised Residual" = round(rstudent(M2)[max_cook_idx], 4),
  "Leverage" = round(hatvalues(M2)[max_cook_idx], 4),
  check.names = FALSE,
  row.names = NULL
)
max_cook_table

# Apply the new leverage cutoff, and compare its classification with M1.
h_m1 <- hatvalues(M1)
h_m2 <- hatvalues(M2)

leverage_compare <- data.frame(
  "Store ID"    = sales$store_id,
  "Leverage M1" = round(h_m1, 4),
  "High in M1"  = ifelse(h_m1 > cutoff_leverage_m1, "Yes", "No"),
  "Leverage M2" = round(h_m2, 4),
  "High in M2"  = ifelse(h_m2 > leverage_cutoff_m2, "Yes", "No"),
  check.names = FALSE,
  row.names = NULL
)

# show only branches flagged in at least one model
leverage_compare[leverage_compare$`High in M1` == "Yes" |
                leverage_compare$`High in M2` == "Yes", ]

# ------------------------------------------------------------------------------------

# ----- Question 3(d) -------------------------------------------------------------------

# -- Omit only the branch with the greatest M2 Cook value, and refit
omit_idx <- which.max(cooks.distance(M2))
omitted_branch <- sales$store_id[omit_idx]

M2_omit <- lm(weekly_sales ~ advertising + customer_visits,
              data = sales[-omit_idx, ])

# -- Calculate full and omitted-case advertising and customer_visits estimates and 
# -- the omitted-minus-full change in each.
terms <- c("advertising", "customer_visits")
coef_compare <- data.frame(
  "Term"         = terms,
  "Full (n=32)"  = coef(M2)[terms],
  "Omitted (n=31)" = coef(M2_omit)[terms],
  check.names = FALSE,
  row.names = NULL
)
coef_compare$`Change (omitted - full)` <-
  coef_compare$`Omitted (n=31)` - coef_compare$`Full (n=32)`
coef_compare$`Sign change` <- ifelse(
  sign(coef_compare$`Omitted (n=31)`) != sign(coef_compare$`Full (n=32)`),
  "Yes", "No"
)
coef_compare

# -- At advertising = 35 and customer_visits = 150, calculate both fitted mean weekly_sales values, 
# -- their difference and percentage change using the Q3(b) formula
new_week <- data.frame(advertising = 35, customer_visits = 150)

fit_full <- predict(M2, newdata = new_week)
fit_omit <- predict(M2_omit, newdata = new_week)

fit_diff <- fit_omit - fit_full
fit_pct  <- 100 * fit_diff / fit_full

data.frame(
  "Full fit (RM1,000)"    = round(fit_full, 4),
  "Omitted fit (RM1,000)" = round(fit_omit, 4),
  "Difference (RM1,000)"  = round(fit_diff, 4),
  "Percentage change (%)" = round(fit_pct, 2),
  check.names = FALSE,
  row.names = NULL
)

# -- Explain why this data-selected omission does not establish that the branch is erroneous.

# This branch was removed because the data flagged it, not because there is
# independent evidence that its record is wrong. A large Cook's distance only
# shows that the branch is unusual relative to *this* model and that the
# estimates are sensitive to it. Its sales may be genuine, for example a
# festive week, a local promotion or a closure, and it may reveal something
# the model misses. Selecting a point because it disagrees with the fit and
# then refitting without it will always make the remaining data look more
# consistent, so the improvement is not evidence of an error. Treating the
# branch as erroneous would require checking it against the source records.
# The omitted-case fit is best read as a sensitivity analysis showing how much
# the conclusions depend on one branch.
# ------------------------------------------------------------------------------------