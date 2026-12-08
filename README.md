# Analysis of Sales Data in R

## Study Objective
To investigate how weekly sales are associated with weekly advertising expenditure, then adjusting for customer visits.

## Study Dataset
```latex
\begin{flushleft}
\begin{tabular}{@{}ll@{}}
\hline
\textbf{Variable} & \textbf{Meaning} \\
\hline
store\_id & Branch ID (S01 - S32) \\
store\_name & Branch label \\
weekly\_sales & Weekly sales revenue (RM1,000) \\
advertising & Weekly advertising expenditure (RM100) \\
customer\_visits & Number of customer visits during the week \\
\hline
\end{tabular}
\end{flushleft}
```

## Screening Conventions (Cutoff Values)
- Absolute Studentised Residuals > 2
- Leverage > $\frac{2p}{n}$
- Cook's Distance > $\frac{4}{n}$

where, $p$ counts the regression coefficients including the intercept and $n$ is the number of observations.

### Loading the dataset 
```{r}
sales <- read.csv("data/STS4407_Tutorial3_Sales.csv")
```

### Quick look at the dataset
```{r}
head(sales, 5)
```

## 1.0 Question 1(a)


### 1.1 Dataset Checks
```{r, message = FALSE, results = "hide"}
colSums(is.na(sales))
nrow(sales)
length(unique(sales$store_id))
```

From the checks, there are no missing values in any of the five columns from the dataset used in this study. There are a total of 32 rows and 32 unique store ID's, where each row is one unique observation from each store branch (Branch 1 - 32).



### 1.2 Quartiles of Weekly Sales
```{r, results = "hide"}
q1 <- quantile(sales$weekly_sales, type = 7, 0.25)
q3 <- quantile(sales$weekly_sales, type = 7, 0.75)
iqr <- q3 - q1
lower_fence <- q1 - (1.5 * iqr)
upper_fence <- q3 + (1.5 * iqr)
```

The first (Q1) and third (Q3) quartiles of the weekly sales revenue were found using the default sample quantile algorithm where Q1 $\approx$ 44.9425 and Q3 $\approx$ 55.9725. Subsequently, using those values, the interquartile range (IQR) was calculated by subtracting Q1 from Q3. The lower and upper fences were then calculated manually using the appropriate formulas:

$$ \text{Lower Fence (L)} = Q1 - 1.5(IQR) $$
$$ \text{Upper Fence (U)} = Q3 + 1.5(IQR) $$
where L $\approx$ 28.3975 and U $\approx$ 72.5175.


```{r, echo = FALSE, results = "hide"}
lower <- sales$store_id[sales$weekly_sales < lower_fence]
upper <- sales$store_id[sales$weekly_sales > upper_fence]
```

Then, the store ID of the values that extend beyond the lower upper and fences were found. The store with ID *S32* was found to have a value less than the lower fence while the store with ID *S30* was found to have a value more than the upper fence. 

Flagged Stores: 

\begin{flushleft}
\begin{tabular}{@{}llr@{}}
\hline
\textbf{Store ID} & \textbf{Store Name} & \textbf{Weekly Sales (RM1000)} \\
\hline
S30 & Branch 30 & 77 \\
S32 & Branch 32 & 10 \\
\hline
\end{tabular}
\end{flushleft}



### 1.3 Boxplot of Weekly Sales Revenue

```{r sales-boxplot, echo=FALSE, message=FALSE, warning=FALSE, fig.width=5, fig.height=4, fig.align='center', out.width='75%'}
library(ggplot2)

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
```

### 1.4 Why a flag is not by itself a reason to delete a record
Flags from the boxplot are any values beyond the lower and upper fences. That rule is a convention for drawing the plot. It is not a test of whether a value is wrong. A flagged week can be a real, valid but otherwise extreme observation, for example, weekly sales during a festive season. A flagged week can also be an error such as a typo, unit mix-up or partial week, or a data-entry fault. Only the second kind of flag is a reason to correct or delete a record, and that has to be shown from the context such as from source records or business notes, not from the boxplot itself. 

## 2.0 Question 1(b)

### 2.1 Model 1 (M1)
```{r, results = "hide"}
M1 <- lm(weekly_sales ~ advertising, data = sales)
```

A linear regression model was fitted to the data where the response is the weekly sales revenue (in RM1,000) and the predictor is the weekly advertising expenditure (in RM100). The fitted regression equation is:

$$\widehat{\text{Weekly Sales}} = 21.1136 + 0.6979 (\text{advertising})$$
Each additional RM100 in weekly advertising expenditure is associated with an increase of approximately RM697.90 in predicted weekly sales revenue, on average. When weekly advertising expenditure is RM0, the model predicts weekly sales revenue of approximately RM21,113.60. 

The model has an R-squared (coefficient of determination) value of approximately 0.6229 which suggests that around 62.29% of the variation in the response variable (weekly sales revenue) is explained by the linear model with weekly advertising expenditure as the predictor. The residual standard error is 7.122 (RM1,000) indicating that observed weekly sales revenue typically deviates from the values predicted by the regression model by approximately RM7,122.

### 2.2 Weekly Sales vs Advertising Scatterplot
```{r, echo = FALSE}
ggplot(sales, aes(x = advertising, y = weekly_sales)) +
  geom_point(color = "steelblue") +
  geom_smooth(method = "lm", formula = y ~ x,
    se = FALSE, color = "red") +
  labs(
    title = "Weekly Sales vs Advertising with fitted regression line",
    x = "Weekly Advertising Expenditure (RM100)",
    y = "Weekly Sales Revenue (RM1000)"
  ) +
  theme_minimal()
```

The scatterplot shows a strong, positive, roughly linear relationship. Most weeks sit close to the fitted line, but a few points fall well away from it with one point near RM3,500 in advertising with sales of about RM70,000, one near RM7,000 with weekly sales of only about RM48,000, and one very low week at about RM1,200 in advertising and RM10,000 in weekly sales. 

The advertising coefficient (0.6979) describes an association, not a causal effect. It tells us how weekly sales revenue and weekly advertising expenditure move together in observational data. It does not tell us how much sales would rise if the firm *chose* to spend one more unit on advertising. Several things could produce the same pattern without advertising driving sales. Confounding variables such as festive seasons or paydays may raise both advertising budgets and sales. Reverse causation is also possible if the firm advertises more in weeks it already expects to sell well. Omitted variables may also account for part of the relationship.

## 3.0 Question 1(c)

### 3.1 Standardised Residuals vs Fitted Values of M1
```{r, echo = FALSE}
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
  theme_minimal()
```

The standardised residuals are plotted against the fitted values to check whether the linear model's assumptions are reasonable. 

Most observations lie in a tight horizontal band around zero with no systematic curve, which suggests a straight line describes the relationship well for most of the data. The smoothed red curve bends sharply at bote ends, but this is driven by a small number of extreme points, not by a consistent pattern across many weeks, so it is not a strong evidence of non-linearity.

For fitted values between approximate RM39,000 and RM58,000 in weekly sales revenue, the spread of the residuals is small and roughly constant, with no funnel shape. Outside this range there are too few points to judge the spread reliably. 


### 3.2 Normal Q-Q Plot of M1
```{r, echo = FALSE}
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
```

A normal Q-Q plot was used to assess whether the regression errors are approximately normally distributed. For M1, most standardised residuals in the centre of the distribution closely follow the reference line. However, two observations in the lower tail and one observation in the upper tail deviate substantially from the line. These departures suggest heavier than normal tails and potentially outlying observations. Although the central points follow the line closely, the extreme departures make normality questionable. This pattern does not, by itself, establish that the linear form of the mean model is incorrect.

A Q-Q plot compares the distribution of the residuals with a theoretical normal distribution after sorting them by size. It does not retain information about their original observation order. Consequently, it cannot reveal if errors from different observations are related. Hence, rearranging the same residuals would leave the Q-Q plot unchanged. Normality and independence are separate assumptions.

## 4.0 Question 2(a)

### 4.1 M1: Externally Studentised Residuals
```{r}
rstudent_m1 <- rstudent(M1)
flag_rstudent <- sales$store_id[abs(rstudent_m1) > 2]
```
The studentised residuals of the M1 model were found and branches were flagged where the absolute value of its studentised residuals exceeded 2. 

Flagged Branches:

\begin{flushleft}
\begin{tabular}{@{}llr@{}}
\hline
\textbf{Store ID} & \textbf{Store Name} & \textbf{Studentised Residual} \\
\hline
S29 & Branch 29 & 4.475580 \\
S31 & Branch 31 & -4.353476 \\
S32 & Branch 32 & -3.597472 \\
\hline
\end{tabular}
\end{flushleft}

```{r, echo = FALSE, results = "hide"}
data.frame(
  "Store ID" = sales$store_id[abs(rstudent_m1) > 2],
  "Store Name" = sales$store_name[abs(rstudent_m1) > 2],
  "Studentised Residual" = rstudent_m1[abs(rstudent_m1) > 2],
  "Absolute Studentised Residual" = abs(rstudent_m1[abs(rstudent_m1) > 2])
)
```

Branch 29 (S29) has the largest absolute externally studentised residual, with a value of 4.475580. Its positive sign indicates that observed weekly sales exceed the value predicted by M1, meaning the model underpredicts the weekly sales. This observation is therefore flagged as a potential outlier in the response, conditional on advertising expenditure.

## 5.0 Question 2(b)

### 5.1 M1 Leverage

```{r, results = "hide"}
p <- M1$rank
n <- nobs(M1)
cutoff_leverage_m1 <- 2 * (p / n)

# Find leverage values of M1 
h <- hatvalues(M1)

# Find the store IDs where the leverage is above the cutoff
sales$store_id[h > cutoff_leverage_m1]
```

The cutoff for Leverage of the M1 model was found using the formula:
$$\text{Leverage Cutoff} = \frac{2p}{n}$$
where, $p$ counts every estimated regression coefficient including the intercept and $n$ is the number of observations. 

**Branches above the M1 leverage cutoff:**

\begin{flushleft}
\begin{tabular}{@{}lll@{}}
\hline
\textbf{Store ID} & \textbf{Store Name} & \textbf{Leverage} \\
\hline
S26 & Branch 26 & 0.1440 \\
S30 & Branch 30 & 0.2591 \\
S31 & Branch 31 & 0.1975 \\
S32 & Branch 32 & 0.1910 \\
\hline
\end{tabular}
\end{flushleft}

### 5.2 Is high leverage the same as a large residual or guaranteed influence?
High leverage is not the same as a large residual, and neither guarantees that an observation is influential. Leverage depends only on the predictor where a branch has high leverage because its advertising expenditure is far from average, which gives it the potential to pull the fitted line. A residual depends on the response where it measures how far actual sales are from the predicted value. A high-leverage branch whose sales lie close to the line follows the trend and has little effect on the fit. 

An observation is influential only when it combines high leverage with a large residual. This is captured by Cook's distance. So, a high leverage branch with a small standardised residual still has a small Cook's distance. Exceeding the $2p/n$ cutoff therefore flags a branch for checking, but influence must be confirmed with Cook's distance. 

## 6.0 Question 2(c)

### 6.1 Cook's Distance
```{r, results = "hide"}
cook_m1 <- cooks.distance(M1)
cutoff_cook_m1 <- 4/n

sales$store_id[cook_m1 > cutoff_cook_m1]

# Determine the three branches with the largest cook's distance
cook_m1_sorted <- sort(cook_m1, decreasing = TRUE)
cook_m1_largest <- head(cook_m1_sorted, 3)

idx <- match(names(cook_m1_largest), rownames(sales))
sales$store_id[idx] # S31, S32, S29
```

The Cook's distance for each branch of the M1 model was found and it's cutoff of $4/n$ where $n$ is the number of observations of M1. Branches 29, 31, and 32 were identified to have Cook values exceeding the cutoff value. 

**Three branches with the largest Cook values:**
\begin{flushleft}
\begin{tabular}{@{}lllll@{}}
\hline
\textbf{Store ID} & \textbf{Store Name} & \textbf{Cook's Distance} & \textbf{Studentised Residual}  & \textbf{Leverage} \\
\hline
S31 & Branch 31 & 1.4587 & -4.3535 & 0.1975 \\
S32 & Branch 32 & 1.0928 & -3.5974 & 0.1910 \\
S29 & Branch 29 & 0.2393 & 4.4756 & 0.0376 \\
\hline
\end{tabular}
\end{flushleft}

Branch 31 (S31) has the greatest Cook's Distance of approximately 1.4587.

**Screening Columns (Do the above values exceed their cutoffs?):**


\begin{flushleft}
\begin{tabular}{@{}l l p{3.2cm} p{3.2cm} p{3.2cm}@{}}
\hline
\textbf{Store ID} & \textbf{Store Name} & \textbf{Cook's Distance $>$ Cutoff} & \textbf{Studentised Residual $>$ Cutoff}  & \textbf{Leverage $>$ Cutoff} \\
\hline
S31 & Branch 31 & Yes & Yes & Yes \\
S32 & Branch 32 & Yes & Yes & Yes \\
S29 & Branch 29 & Yes & Yes & No \\
\hline
\end{tabular}
\end{flushleft}

where,
$$\text{Cook's Distance Cutoff} = 4/n = 0.125$$
$$\text{Studentised Residual Cutoff} = 2$$
$$\text{Leverage Cutoff} = 2p/n = 0.125$$



## 7.0 Question 3(a)

### 7.1 Refitting the model

```{r, results = "hide"}
sales_omit <- sales[sales$store_id != "S31", ] # omitted-case data

M1_refit <- lm(weekly_sales ~ advertising, data = sales_omit)

omitted_slope <- coef(M1_refit)[2] # 0.8532805
full_slope <- coef(M1)[2] # 0.6979

# omitted_slope - full_slope
diff_slope <- omitted_slope - full_slope # 0.1553525

# -- Does the direction change?
sign(full_slope) == sign(omitted_slope) # TRUE: no change in direction

# -- relative change
100 * diff_slope / full_slope # ~22.3% increase
```

The value with the greatest M1 Cook's Distance value omitted from the data (Branch 31) and a linear model was refitted onto the omitted-case data.

**Comparison of Full-Data and Omitted-Case:**
\begin{flushleft}
\begin{tabular}{@{}l l p{3.2cm} p{3.2cm} p{3.2cm}@{}}
\hline
\textbf{Model} & \textbf{Intercept} & \textbf{Advertising Coefficient} & \textbf{Standard Error}  & \textbf{95\% Confidence Interval} \\
\hline
Full-Data & 21.11 & 0.6979 & 0.0991 & (0.4955 - 0.9004) \\
Omitted-Case & 15.64 & 0.8533 & 0.0862 & (0.6771, 1.03) \\
\hline
\end{tabular}
\end{flushleft}

Omitting branch 31 increased the advertising coefficient from 0.6979 to
0.8533, a change of +0.1554 (about 22%). In context, the estimated increase in
weekly sales associated with each additional RM100 of advertising rises from
about RM698 to about RM853. The coefficient is positive in both models, so the
direction of the relationship does not change, only its strength.

The slope increased because the omitted branch had high advertising but
unusually low sales, which pulled the full-data line downward. Removing it
also lowered the intercept (21.11 to 15.64) and the standard error
(0.0991 to 0.0862), because that branch contributed a large share of the
residual variation.

The two 95% confidence intervals overlap substantially, and each point estimate
lies inside the other model's interval. One branch therefore changes the
size of the estimated association noticeably but does not change the
conclusion that advertising and weekly sales are positively associated. The
omitted-case interval should also be read with caution: the branch was
removed *because* it fit poorly, so the narrower interval overstates how
precisely the slope is known.

## 8.0 Question 3(b)

### 8.1 Fitted Values of new advertising data

```{r, results = "hide"}
new_advertising <- data.frame(advertising = c(25, 35, 45))

# Full-Data Model Predictions for new weights
fitted_vals_full <- predict(M1, newdata = new_advertising)

# Omitted-Data Model Predictions for new weights
fitted_vals_omitted <- predict(M1_refit, newdata = new_advertising)
```

\begin{flushleft}
\begin{tabular}{@{}p{2.2cm} p{2.2cm} p{2.2cm} p{2.2cm} p{2.2cm} p{2.2cm}@{}}
\hline
\textbf{Advertising Expenditure (RM100)} & \textbf{Full-Model Fitted Value} & \textbf{Omitted-Model Fitted Value} & \textbf{Difference in Fitted Values}  & \textbf{Percentage Change} & \textbf{Absolute Percentage Change} \\
\hline
25 & 38.5612 & 36.9762 & -1.5856 & -4.1120 & 4.1120 \\
35 & 45.5411 & 45.5090 & -0.0321 & -0.0705 & 0.0705 \\
45 & 52.5204 & 54.0418 & 1.5214 & 2.8968 & 2.8968 \\
\hline
\end{tabular}
\end{flushleft}

The largest absolute percentage change occurs at an advertising expenditure of
RM2,500, where omitting the branch lowers the predicted weekly sales by about
RM1,586 (approximately 4.11%). At RM3,500 the two models give almost the same
prediction (a change of about 0.07%), and at RM4,500 the omitted-case model
predicts about RM1,521 more (2.90%).

All changes are below 5%, so within this range the predictions are fairly
robust to the omitted branch. The sensitivity would continue to grow for
advertising values further from the centre, particularly outside the
observed data.


## 9.0 Question 3(c)

### 9.1 Model 2 (M2)

```{r, results = "hide"}
M2 <- lm(weekly_sales ~ advertising + customer_visits, data = sales)
```

A second linear model (M2) was fitted to the data with no branches omitted where the response is the weekly sales revenue (RM1,000) and the predictors are weekly advertising expenditure (RM100) and number of customer visits during the week.

**Regression Equation**:

$$\text{Weekly Sales} = 12.47 + 0.47(\text{advertising}) + 0.11(\text{customer visits})$$

Holding customer visits fixed, each additional RM100 in weekly advertising expenditure is associated with,an increase of approximately RM470 in predicted weekly sales revenue, on average. This is smaller than the M1,estimate (about RM698), which suggests that part of the association between advertising and sales in M1 was shared with customer visits. Since advertising may raise sales partly by bringing in more customers, this coefficient describes the association with sales beyond what customer visits account for. It is not the total effect of advertising, and like M1, it is an association rather than a causal effect.

### 9.2 M2 Residual Plot

```{r, echo = FALSE}
m2_diag <- data.frame(
  fitted    = fitted(M2),
  std_resid = rstandard(M2)
)

ggplot(m2_diag, aes(x = fitted, y = std_resid)) +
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
```

Most standardised residuals lie in a narrow band around zero (roughly between
−0.6 and +0.9) with no clear curve or funnel shape. This suggests that the
linear form and the constant-variance assumption are reasonable for the bulk
of the branches once customer visits are included. As with M1, the red smoothed
curve bends at the edges. This is driven by a few isolated points where data
are sparse, so it is not strong evidence of non-linearity.

Three branches stand out with standardised residuals beyond ±2:

- one at a fitted value of about RM45,000 with a residual of about +4.0, the
  largest in the model;
- one at about RM27,000 with a residual of about −3.0;
- one at about RM56,000 with a residual of about −2.3.

Compared with M1, the large positive outlier has become *more* extreme
(about +3.5 to +4.0). Adding customer visits does not explain its unusually
high sales, and the smaller residual standard error of M2 makes it stand out
further. The branch at the far right (fitted value about RM81,000) has a
small residual, so it follows the trend despite its extreme position.


## 9.3 M2 Normal Q-Q Plot

```{r, echo = FALSE}
ggplot(m2_diag, aes(sample = std_resid)) +
  stat_qq(colour = "#245570", size = 2.5) +
  stat_qq_line(colour = "#C0392B") +
  labs(
    title = "M2: Normal Q-Q Plot of Standardised Residuals",
    x = "Theoretical quantiles",
    y = "Standardised residuals"
  ) +
  theme_minimal(base_size = 12)
```

The middle residuals follow the reference line closely, so the centre of the
distribution is consistent with normality. Both tails depart from the line where
the largest residuals lie above it and the smallest lie below it, with the
+4.0 and −3.0 points far from the line. The residuals are therefore
heavier-tailed than a normal distribution, mainly because of a few extreme
branches.

With only 32 branches, this departure matters for inference. Standard errors,
confidence intervals and p-values for M2 may be unreliable, and the
coefficient estimates are likely to be sensitive to these branches. This is
investigated using Cook's distance in the next section.

## 9.4 Cook's Distance of M2

```{r, results = "hide"}
# -- Recalculate p, 2p/n and 4/n
p_M2 <- M2$rank # 3
n_M2 <- nobs(M2) # 32
leverage_cutoff_m2 <- 2 * (p_M2 / n_M2) # 0.1875125
cook_cutoff_m2 <- 4 / n_M2 # 0.125

cook_m2 <- cooks.distance(M2)
sales$store_id[which.max(cook_m2)] # S31
max_cook_idx <- which.max(cook_m2)
```

The cutoffs for Cook's distance and Leverage were recalculated for Model 2 (M2) where the cutoff for Cook's distance is 0.125 and the leverage cutoff is approximately 0.1875. Then, Cook's distance for M2 were found and Branch 31 was identified to be the branch with the largest Cook value. 

**Branch 31:**
\begin{flushleft}
\begin{tabular}{@{}lll p{4cm} l@{}}
\hline
\textbf{Store ID} & \textbf{Store Name} & \textbf{Cook's Distance} & \textbf{Externally Studentised Residual}  & \textbf{Leverage} \\
\hline
S31 & Branch 31 & 3.2561 & -2.4663 & 0.6537 \\
\hline
\end{tabular}
\end{flushleft}

**Flagged Leverage Comparison; M1 vs M2:**
\begin{flushleft}
\begin{tabular}{@{}p{3cm} p{3cm} p{2.5cm} p{3cm} p{2.5cm}@{}}
\hline
\textbf{Store ID} & \textbf{Leverage M1} & \textbf{Leverage M1 > Cutoff M1} & \textbf{Leverage M2}  & \textbf{Leverage M2 > Cutoff M2} \\
\hline
S26 & 0.1440 & Yes & 0.1456 & No \\
S30 & 0.2591 & Yes & 0.3888 & Yes \\
S31 & 0.1975 & Yes & 0.6537 & Yes \\
S32 & 0.1910 & Yes & 0.2069 & Yes \\
\hline
\end{tabular}
\end{flushleft}

The leverage cutoff rises from $\frac{2(2)}{32} = 0.125$ in M1 to $\frac{2(3)}{32} = 0.1875$ in
M2, because M2 estimates one extra parameter.

- **S26** is the only change in classification. It is flagged in M1 but not in
  M2. Its leverage barely changes (0.1440 to 0.1456), so it drops below the
  threshold only because the cutoff rose. Its position relative to the other
  branches has not changed.
- **S30, S31 and S32** remain high-leverage in both models. No new branches
  are flagged in M2.
- **S31** shows the largest increase, from 0.1975 to 0.6537, more than three
  times its M1 value.
  Its advertising alone is only moderately unusual, so its customer visits
  (or the combination of advertising and visits) must be very different from
  the other branches. S31 is by far the most extreme branch in the predictor
  space of M2.
- **S30** also increases substantially (0.2591 to 0.3888), while **S32**
  rises only slightly (0.1910 to 0.2069).

Every branch's leverage either increases or stays about the same. This is
expected, because adding a predictor can only add to the ways a branch can be
unusual. Leverage, however, measures only the *potential* to influence the fit.
Whether S30, S31 or S32 actually affects the M2 estimates depends on its
residual as well, which is assessed using Cook's distance.

## 10.0 Question 3(d)

### 10.1 Refitted M2 
```{r, results = "hide"}
omit_idx <- which.max(cooks.distance(M2))
omitted_branch <- sales$store_id[omit_idx]

M2_omit <- lm(weekly_sales ~ advertising + customer_visits,
              data = sales[-omit_idx, ])
```

The branch with the largest Cook's distance (Branch 31) was omitted from the data and a linear was refitted using the omitted data where the response is the weekly sales revenue (RM1,000), with predictors weekly advertising expenditure (RM100) and number of customer visits during the week. 

**Comparison of Estimates between Full and Omitted Cases**:
\begin{flushleft}
\begin{tabular}{@{}p{3cm} p{3cm} p{2.5cm} p{3cm} p{2.5cm}@{}}
\hline
\textbf{Term} & \textbf{Full} & \textbf{Omitted} & \textbf{Change (Omitted - Full)}  & \textbf{Sign Change} \\
\hline
advertising & 0.4680 & 0.7873 & 0.3193 & No \\
customer\_visits & 0.1106 & 0.0224 & -0.08829 & No \\
\hline
\end{tabular}
\end{flushleft}

Omitting branch 31 changes both coefficients substantially. The advertising coefficient increases from 0.4680 
to 0.7873 (a change of +0.3193, about 68%), so the estimated increase in weekly sales associated with an additional RM100 of advertising, holding customer visits fixed, rises from about RM468 to about RM787. The customer visits coefficient falls from 0.1106 to 0.0224 (a change of −0.0883, about 80%), so its association with sales almost disappears. When S31 is omitted, the advertising coefficient increases while the customer visits coefficient decreases, although both remain positive.

### 10.2 Fitted Values

```{r, results = "hide"}
new_week <- data.frame(advertising = 35, customer_visits = 150)
fit_full <- predict(M2, newdata = new_week)
fit_omit <- predict(M2_omit, newdata = new_week)
fit_diff <- fit_omit - fit_full
fit_pct  <- 100 * fit_diff / fit_full
```

\begin{flushleft}
\begin{tabular}{@{}p{2cm} p{2cm} p{2cm} p{2cm} p{2cm} p{2cm}@{}}
\hline
\textbf{Advertising (RM100)} & \textbf{Customer Visits per week} & \textbf{Full Fit (RM1,000)} & \textbf{Omitted Fit (RM1,000)} & Difference (RM,1000) & \textbf{Percentage Change (\%)} \\
\hline
35 & 150 & 45.4408 & 45.4928 & 0.0519 & 0.11 \\
\hline
\end{tabular}
\end{flushleft}

For a branch with weekly advertising expenditure of RM3,500 and 150 customer
visits during the week, the full model predicts mean weekly sales revenue of about RM45,441 and the
omitted-case model predicts about RM45,493. The difference is only about
RM52, an increase of approximately 0.11%.

### 10.3 The data-selected omission does not establish that the omitted branch is erroneous

This branch was removed because the data flagged it, not because there is
independent evidence that its record is wrong. A large Cook's distance only
shows that the branch is unusual relative to *this* model and that the
estimates are sensitive to it. Its sales may be genuine, for example a
festive week, a local promotion or a closure, and it may reveal something
the model misses. Selecting a point because it disagrees with the fit and
then refitting without it will always make the remaining data look more
consistent, so the improvement is not evidence of an error. Treating the
branch as erroneous would require checking it against the source records.
The omitted-case fit is best read as a sensitivity analysis showing how much
the conclusions depend on one branch.