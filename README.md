Multiple Linear Regression in RStudio (`mtcars`)
================

This practical project demonstrates how to build, interpret, and
evaluate multiple linear regression models in RStudio using R’s built-in
`mtcars` dataset (32 automobile models and 11 numeric variables). Built
purely in base R with no extra package installations required, every
section runs smoothly out of the box.

## 1. Load and Inspect the Dataset

``` r
data(mtcars)

# View the first 6 rows
head(mtcars)
```

    ##                    mpg cyl disp  hp drat    wt  qsec vs am gear carb
    ## Mazda RX4         21.0   6  160 110 3.90 2.620 16.46  0  1    4    4
    ## Mazda RX4 Wag     21.0   6  160 110 3.90 2.875 17.02  0  1    4    4
    ## Datsun 710        22.8   4  108  93 3.85 2.320 18.61  1  1    4    1
    ## Hornet 4 Drive    21.4   6  258 110 3.08 3.215 19.44  1  0    3    1
    ## Hornet Sportabout 18.7   8  360 175 3.15 3.440 17.02  0  0    3    2
    ## Valiant           18.1   6  225 105 2.76 3.460 20.22  1  0    3    1

``` r
# Check structure, dimensions, and summary statistics
str(mtcars)
```

    ## 'data.frame':    32 obs. of  11 variables:
    ##  $ mpg : num  21 21 22.8 21.4 18.7 18.1 14.3 24.4 22.8 19.2 ...
    ##  $ cyl : num  6 6 4 6 8 6 8 4 4 6 ...
    ##  $ disp: num  160 160 108 258 360 ...
    ##  $ hp  : num  110 110 93 110 175 105 245 62 95 123 ...
    ##  $ drat: num  3.9 3.9 3.85 3.08 3.15 2.76 3.21 3.69 3.92 3.92 ...
    ##  $ wt  : num  2.62 2.88 2.32 3.21 3.44 ...
    ##  $ qsec: num  16.5 17 18.6 19.4 17 ...
    ##  $ vs  : num  0 0 1 1 0 1 0 1 1 1 ...
    ##  $ am  : num  1 1 1 0 0 0 0 0 0 0 ...
    ##  $ gear: num  4 4 4 3 3 3 3 4 4 4 ...
    ##  $ carb: num  4 4 1 1 2 1 4 2 2 4 ...

``` r
dim(mtcars)      # 32 rows (observations), 11 columns (variables)
```

    ## [1] 32 11

``` r
summary(mtcars)
```

    ##       mpg             cyl             disp             hp       
    ##  Min.   :10.40   Min.   :4.000   Min.   : 71.1   Min.   : 52.0  
    ##  1st Qu.:15.43   1st Qu.:4.000   1st Qu.:120.8   1st Qu.: 96.5  
    ##  Median :19.20   Median :6.000   Median :196.3   Median :123.0  
    ##  Mean   :20.09   Mean   :6.188   Mean   :230.7   Mean   :146.7  
    ##  3rd Qu.:22.80   3rd Qu.:8.000   3rd Qu.:326.0   3rd Qu.:180.0  
    ##  Max.   :33.90   Max.   :8.000   Max.   :472.0   Max.   :335.0  
    ##       drat             wt             qsec             vs        
    ##  Min.   :2.760   Min.   :1.513   Min.   :14.50   Min.   :0.0000  
    ##  1st Qu.:3.080   1st Qu.:2.581   1st Qu.:16.89   1st Qu.:0.0000  
    ##  Median :3.695   Median :3.325   Median :17.71   Median :0.0000  
    ##  Mean   :3.597   Mean   :3.217   Mean   :17.85   Mean   :0.4375  
    ##  3rd Qu.:3.920   3rd Qu.:3.610   3rd Qu.:18.90   3rd Qu.:1.0000  
    ##  Max.   :4.930   Max.   :5.424   Max.   :22.90   Max.   :1.0000  
    ##        am              gear            carb      
    ##  Min.   :0.0000   Min.   :3.000   Min.   :1.000  
    ##  1st Qu.:0.0000   1st Qu.:3.000   1st Qu.:2.000  
    ##  Median :0.0000   Median :4.000   Median :2.000  
    ##  Mean   :0.4062   Mean   :3.688   Mean   :2.812  
    ##  3rd Qu.:1.0000   3rd Qu.:4.000   3rd Qu.:4.000  
    ##  Max.   :1.0000   Max.   :5.000   Max.   :8.000

``` r
# Check for missing values (NA)
cat("Total missing values:", sum(is.na(mtcars)), "\n")
```

    ## Total missing values: 0

**Variable Dictionary:**

- `mpg`: Miles/(US) gallon (Dependent variable / Y)
- `cyl`: Number of cylinders (4, 6, 8)
- `disp`: Displacement (cu.in.)
- `hp`: Gross horsepower
- `drat`: Rear axle ratio
- `wt`: Weight (1000 lbs)
- `qsec`: 1/4 mile time (seconds; lower = faster acceleration)
- `vs`: Engine shape (0 = V-shaped, 1 = straight)
- `am`: Transmission (0 = automatic, 1 = manual)
- `gear`: Number of forward gears
- `carb`: Number of carburetors

## 2. Exploratory Data Analysis (EDA)

``` r
# Correlation matrix (rounded to 2 decimals)
cor_matrix <- round(cor(mtcars), 2)
print(cor_matrix)
```

    ##        mpg   cyl  disp    hp  drat    wt  qsec    vs    am  gear  carb
    ## mpg   1.00 -0.85 -0.85 -0.78  0.68 -0.87  0.42  0.66  0.60  0.48 -0.55
    ## cyl  -0.85  1.00  0.90  0.83 -0.70  0.78 -0.59 -0.81 -0.52 -0.49  0.53
    ## disp -0.85  0.90  1.00  0.79 -0.71  0.89 -0.43 -0.71 -0.59 -0.56  0.39
    ## hp   -0.78  0.83  0.79  1.00 -0.45  0.66 -0.71 -0.72 -0.24 -0.13  0.75
    ## drat  0.68 -0.70 -0.71 -0.45  1.00 -0.71  0.09  0.44  0.71  0.70 -0.09
    ## wt   -0.87  0.78  0.89  0.66 -0.71  1.00 -0.17 -0.55 -0.69 -0.58  0.43
    ## qsec  0.42 -0.59 -0.43 -0.71  0.09 -0.17  1.00  0.74 -0.23 -0.21 -0.66
    ## vs    0.66 -0.81 -0.71 -0.72  0.44 -0.55  0.74  1.00  0.17  0.21 -0.57
    ## am    0.60 -0.52 -0.59 -0.24  0.71 -0.69 -0.23  0.17  1.00  0.79  0.06
    ## gear  0.48 -0.49 -0.56 -0.13  0.70 -0.58 -0.21  0.21  0.79  1.00  0.27
    ## carb -0.55  0.53  0.39  0.75 -0.09  0.43 -0.66 -0.57  0.06  0.27  1.00

``` r
# Correlations sorted against our target variable (mpg)
mpg_corr <- sort(cor_matrix[, "mpg"], decreasing = TRUE)
print(mpg_corr)
```

    ##   mpg  drat    vs    am  gear  qsec  carb    hp   cyl  disp    wt 
    ##  1.00  0.68  0.66  0.60  0.48  0.42 -0.55 -0.78 -0.85 -0.85 -0.87

``` r
# Distribution of the target variable (mpg)
hist(mtcars$mpg,
     main = "Distribution of Fuel Efficiency (mpg)",
     xlab = "Miles per Gallon (mpg)",
     col  = "steelblue",
     border = "white")
```

![](figures/eda-histogram-1.png)<!-- -->

``` r
# Visual scatterplot matrix of key candidate variables
pairs(mtcars[, c("mpg", "wt", "hp", "disp", "cyl", "qsec", "am")],
      main = "Scatterplot Matrix: Key mtcars Variables",
      pch  = 19,
      col  = rgb(0.2, 0.4, 0.7, 0.7))
```

![](figures/eda-pairs-1.png)<!-- -->

``` r
# Boxplot comparing automatic (0) vs manual (1) transmission
boxplot(mpg ~ factor(am, labels = c("Automatic", "Manual")),
        data = mtcars,
        main = "MPG by Transmission Type",
        xlab = "Transmission",
        ylab = "Miles per Gallon (mpg)",
        col  = c("lightcoral", "lightgreen"))
```

![](figures/eda-boxplot-1.png)<!-- -->

## 3. Build Multiple Linear Regression Models

``` r
# Model A (Full Model): Include all 10 predictors
model_full <- lm(mpg ~ ., data = mtcars)
summary(model_full)
```

    ## 
    ## Call:
    ## lm(formula = mpg ~ ., data = mtcars)
    ## 
    ## Residuals:
    ##     Min      1Q  Median      3Q     Max 
    ## -3.4506 -1.6044 -0.1196  1.2193  4.6271 
    ## 
    ## Coefficients:
    ##             Estimate Std. Error t value Pr(>|t|)  
    ## (Intercept) 12.30337   18.71788   0.657   0.5181  
    ## cyl         -0.11144    1.04502  -0.107   0.9161  
    ## disp         0.01334    0.01786   0.747   0.4635  
    ## hp          -0.02148    0.02177  -0.987   0.3350  
    ## drat         0.78711    1.63537   0.481   0.6353  
    ## wt          -3.71530    1.89441  -1.961   0.0633 .
    ## qsec         0.82104    0.73084   1.123   0.2739  
    ## vs           0.31776    2.10451   0.151   0.8814  
    ## am           2.52023    2.05665   1.225   0.2340  
    ## gear         0.65541    1.49326   0.439   0.6652  
    ## carb        -0.19942    0.82875  -0.241   0.8122  
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 2.65 on 21 degrees of freedom
    ## Multiple R-squared:  0.869,  Adjusted R-squared:  0.8066 
    ## F-statistic: 13.93 on 10 and 21 DF,  p-value: 3.793e-07

``` r
# Model B (Selected Predictors): Weight, Horsepower, Quarter-mile time, Transmission
# Note: `am` is coded 0 (automatic) and 1 (manual), so its coefficient represents
# the estimated MPG difference for manual vs. automatic holding other variables constant.
model_selected <- lm(mpg ~ wt + hp + qsec + am, data = mtcars)
summary(model_selected)
```

    ## 
    ## Call:
    ## lm(formula = mpg ~ wt + hp + qsec + am, data = mtcars)
    ## 
    ## Residuals:
    ##     Min      1Q  Median      3Q     Max 
    ## -3.4975 -1.5902 -0.1122  1.1795  4.5404 
    ## 
    ## Coefficients:
    ##             Estimate Std. Error t value Pr(>|t|)   
    ## (Intercept) 17.44019    9.31887   1.871  0.07215 . 
    ## wt          -3.23810    0.88990  -3.639  0.00114 **
    ## hp          -0.01765    0.01415  -1.247  0.22309   
    ## qsec         0.81060    0.43887   1.847  0.07573 . 
    ## am           2.92550    1.39715   2.094  0.04579 * 
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 2.435 on 27 degrees of freedom
    ## Multiple R-squared:  0.8579, Adjusted R-squared:  0.8368 
    ## F-statistic: 40.74 on 4 and 27 DF,  p-value: 4.589e-11

``` r
# Model C (Simple Baseline): Only Weight and Horsepower
model_simple <- lm(mpg ~ wt + hp, data = mtcars)
summary(model_simple)
```

    ## 
    ## Call:
    ## lm(formula = mpg ~ wt + hp, data = mtcars)
    ## 
    ## Residuals:
    ##    Min     1Q Median     3Q    Max 
    ## -3.941 -1.600 -0.182  1.050  5.854 
    ## 
    ## Coefficients:
    ##             Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept) 37.22727    1.59879  23.285  < 2e-16 ***
    ## wt          -3.87783    0.63273  -6.129 1.12e-06 ***
    ## hp          -0.03177    0.00903  -3.519  0.00145 ** 
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 2.593 on 29 degrees of freedom
    ## Multiple R-squared:  0.8268, Adjusted R-squared:  0.8148 
    ## F-statistic: 69.21 on 2 and 29 DF,  p-value: 9.109e-12

## 4. Interpreting Coefficients & Confidence Intervals

``` r
# Print coefficients and 95% confidence intervals for Model B
cat("\n--- Model B Coefficients & 95% Confidence Intervals ---\n")
```

    ## 
    ## --- Model B Coefficients & 95% Confidence Intervals ---

``` r
print(round(cbind(
  Estimate = coef(model_selected),
  confint(model_selected, level = 0.95)
), 4))
```

    ##             Estimate   2.5 %  97.5 %
    ## (Intercept)  17.4402 -1.6805 36.5609
    ## wt           -3.2381 -5.0640 -1.4122
    ## hp           -0.0176 -0.0467  0.0114
    ## qsec          0.8106 -0.0899  1.7111
    ## am            2.9255  0.0588  5.7922

**How to read `summary(model_selected)`:**

1.  **Estimate (Beta):** Expected change in `mpg` for a 1-unit increase
    in that predictor, holding all other predictors constant (*ceteris
    paribus*). Example: `wt` is measured in 1,000 lbs, so a negative
    beta means heavier cars get lower `mpg`.
2.  **`Pr(>|t|)` (p-value):** Values `< 0.05` suggest the predictor is
    statistically significant at the 5% level given the other variables
    in the model.
3.  **Multiple R-squared:** Proportion of variance in `mpg` explained by
    the model.
4.  **Adjusted R-squared:** R-squared penalized for the number of
    predictors; always prefer Adjusted R-squared when comparing multiple
    regression models.
5.  **F-statistic p-value:** Tests whether at least one predictor has a
    non-zero slope.

## 5. Checking Regression Assumptions (Diagnostics)

``` r
# Produce the 4 standard base-R diagnostic plots in a 2x2 grid
par(mfrow = c(2, 2))
plot(model_selected)
```

![](figures/diagnostic-plots-1.png)<!-- -->

``` r
par(mfrow = c(1, 1))  # Reset layout back to 1 plot per panel
```

**What to look for in the 4 plots:**

1.  **Residuals vs Fitted:** Linearity & constant variance (look for a
    flat red line, no curve/funnel).
2.  **Normal Q-Q:** Normality of residuals (points should roughly follow
    the diagonal line).
3.  **Scale-Location:** Homoscedasticity (horizontal line with evenly
    spread points).
4.  **Residuals vs Leverage:** Influential outliers (watch for points
    beyond Cook’s distance dashed lines).

``` r
# Formal normality test on residuals (H0: residuals are normally distributed)
cat("\n--- Shapiro-Wilk Normality Test on Residuals (Model B) ---\n")
```

    ## 
    ## --- Shapiro-Wilk Normality Test on Residuals (Model B) ---

``` r
print(shapiro.test(residuals(model_selected)))
```

    ## 
    ##  Shapiro-Wilk normality test
    ## 
    ## data:  residuals(model_selected)
    ## W = 0.93924, p-value = 0.07126

## 6. Checking Multicollinearity (VIF — Variance Inflation Factor)

Rule of thumb: **VIF \> 5** suggests moderate collinearity; **VIF \>
10** is high.

``` r
# Helper function using base R only (no extra packages required)
calculate_vif <- function(model) {
  x <- model.matrix(model)[, -1, drop = FALSE]  # Drop intercept column
  vifs <- numeric(ncol(x))
  names(vifs) <- colnames(x)
  for (i in seq_len(ncol(x))) {
    r2 <- summary(lm(x[, i] ~ x[, -i]))$r.squared
    vifs[i] <- 1 / (1 - r2)
  }
  return(round(vifs, 2))
}

cat("\n--- VIF for Full Model (notice high collinearity among disp, cyl, wt) ---\n")
```

    ## 
    ## --- VIF for Full Model (notice high collinearity among disp, cyl, wt) ---

``` r
print(calculate_vif(model_full))
```

    ##   cyl  disp    hp  drat    wt  qsec    vs    am  gear  carb 
    ## 15.37 21.62  9.83  3.37 15.16  7.53  4.97  4.65  5.36  7.91

``` r
cat("\n--- VIF for Selected Model (lower, healthier collinearity) ---\n")
```

    ## 
    ## --- VIF for Selected Model (lower, healthier collinearity) ---

``` r
print(calculate_vif(model_selected))
```

    ##   wt   hp qsec   am 
    ## 3.96 4.92 3.22 2.54

``` r
# Optional verification if the `car` package is installed
if (requireNamespace("car", quietly = TRUE)) {
  cat("\n--- Verification using car::vif() ---\n")
  print(round(car::vif(model_selected), 2))
}
```

    ## 
    ## --- Verification using car::vif() ---
    ##   wt   hp qsec   am 
    ## 3.96 4.92 3.22 2.54

## 7. Model Comparison & Stepwise Feature Selection

``` r
# Compare models using Adjusted R-squared, AIC, and BIC
comparison_table <- data.frame(
  Model       = c("Simple (wt + hp)", "Selected (wt + hp + qsec + am)", "Full (all 10)"),
  Adj_R2      = round(c(summary(model_simple)$adj.r.squared,
                        summary(model_selected)$adj.r.squared,
                        summary(model_full)$adj.r.squared), 4),
  RSE         = round(c(summary(model_simple)$sigma,
                        summary(model_selected)$sigma,
                        summary(model_full)$sigma), 3),
  AIC         = round(c(AIC(model_simple), AIC(model_selected), AIC(model_full)), 2),
  BIC         = round(c(BIC(model_simple), BIC(model_selected), BIC(model_full)), 2)
)
cat("\n--- Model Comparison Table ---\n")
```

    ## 
    ## --- Model Comparison Table ---

``` r
print(comparison_table)
```

    ##                            Model Adj_R2   RSE    AIC    BIC
    ## 1               Simple (wt + hp) 0.8148 2.593 156.65 162.52
    ## 2 Selected (wt + hp + qsec + am) 0.8368 2.435 154.33 163.12
    ## 3                  Full (all 10) 0.8066 2.650 163.71 181.30

``` r
# Nested F-test (ANOVA): Does adding predictors significantly improve fit?
cat("\n--- ANOVA: Simple vs Selected ---\n")
```

    ## 
    ## --- ANOVA: Simple vs Selected ---

``` r
print(anova(model_simple, model_selected))
```

    ## Analysis of Variance Table
    ## 
    ## Model 1: mpg ~ wt + hp
    ## Model 2: mpg ~ wt + hp + qsec + am
    ##   Res.Df    RSS Df Sum of Sq      F  Pr(>F)  
    ## 1     29 195.05                              
    ## 2     27 160.07  2    34.981 2.9503 0.06937 .
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
cat("\n--- ANOVA: Selected vs Full ---\n")
```

    ## 
    ## --- ANOVA: Selected vs Full ---

``` r
print(anova(model_selected, model_full))
```

    ## Analysis of Variance Table
    ## 
    ## Model 1: mpg ~ wt + hp + qsec + am
    ## Model 2: mpg ~ cyl + disp + hp + drat + wt + qsec + vs + am + gear + carb
    ##   Res.Df    RSS Df Sum of Sq      F Pr(>F)
    ## 1     27 160.07                           
    ## 2     21 147.49  6    12.572 0.2983 0.9308

``` r
# Automated bidirectional stepwise selection by AIC
model_step <- step(model_full, direction = "both", trace = 0)
cat("\n--- Best Model Selected by Stepwise AIC ---\n")
```

    ## 
    ## --- Best Model Selected by Stepwise AIC ---

``` r
print(summary(model_step)$call)
```

    ## lm(formula = mpg ~ wt + qsec + am, data = mtcars)

``` r
print(round(summary(model_step)$coefficients, 4))
```

    ##             Estimate Std. Error t value Pr(>|t|)
    ## (Intercept)   9.6178     6.9596  1.3819   0.1779
    ## wt           -3.9165     0.7112 -5.5069   0.0000
    ## qsec          1.2259     0.2887  4.2467   0.0002
    ## am            2.9358     1.4109  2.0808   0.0467

## 8. Making Predictions (Confidence vs. Prediction Intervals)

``` r
# Predict MPG for two hypothetical cars
new_cars <- data.frame(
  wt   = c(2.5, 3.2),   # 2,500 lbs and 3,200 lbs
  hp   = c(110, 175),
  qsec = c(18.5, 16.8),
  am   = c(1, 0)        # Car 1: Manual, Car 2: Automatic
)

# Confidence interval = uncertainty in the AVERAGE mpg for cars with these specs
pred_conf <- predict(model_selected, newdata = new_cars, interval = "confidence", level = 0.95)
cat("\n--- 95% Confidence Intervals (Mean Response) ---\n")
```

    ## 
    ## --- 95% Confidence Intervals (Mean Response) ---

``` r
print(round(cbind(new_cars, pred_conf), 2))
```

    ##    wt  hp qsec am   fit   lwr   upr
    ## 1 2.5 110 18.5  1 25.33 23.74 26.91
    ## 2 3.2 175 16.8  0 17.61 15.79 19.42

``` r
# Prediction interval = uncertainty for a SINGLE new car (always wider)
pred_indiv <- predict(model_selected, newdata = new_cars, interval = "prediction", level = 0.95)
cat("\n--- 95% Prediction Intervals (Individual Car) ---\n")
```

    ## 
    ## --- 95% Prediction Intervals (Individual Car) ---

``` r
print(round(cbind(new_cars, pred_indiv), 2))
```

    ##    wt  hp qsec am   fit   lwr   upr
    ## 1 2.5 110 18.5  1 25.33 20.09 30.57
    ## 2 3.2 175 16.8  0 17.61 12.29 22.92

## 9. Quick Train / Test Split Validation

``` r
set.seed(42)  # Ensures reproducible split
train_idx  <- sample(seq_len(nrow(mtcars)), size = floor(0.75 * nrow(mtcars)))
train_data <- mtcars[train_idx, ]   # 24 cars (75%)
test_data  <- mtcars[-train_idx, ]  # 8 cars  (25%)

# Fit Model B on training data only
model_train <- lm(mpg ~ wt + hp + qsec + am, data = train_data)

# Evaluate on unseen test data
test_preds <- predict(model_train, newdata = test_data)
test_error <- test_data$mpg - test_preds

rmse <- sqrt(mean(test_error^2))
mae  <- mean(abs(test_error))
ss_res <- sum(test_error^2)
ss_tot <- sum((test_data$mpg - mean(test_data$mpg))^2)
test_r2 <- 1 - (ss_res / ss_tot)

cat("\n--- Out-of-Sample Test Metrics (8 Unseen Cars) ---\n")
```

    ## 
    ## --- Out-of-Sample Test Metrics (8 Unseen Cars) ---

``` r
cat("RMSE   :", round(rmse, 3), "mpg\n")
```

    ## RMSE   : 3.252 mpg

``` r
cat("MAE    :", round(mae, 3), "mpg\n")
```

    ## MAE    : 2.849 mpg

``` r
cat("Test R2:", round(test_r2, 3), "\n")
```

    ## Test R2: 0.775

``` r
# Plot Actual vs Predicted MPG on the test set
plot(test_data$mpg, test_preds,
     main = "Test Set: Actual vs Predicted MPG",
     xlab = "Actual MPG",
     ylab = "Predicted MPG",
     pch  = 19,
     col  = "darkgreen",
     xlim = range(c(test_data$mpg, test_preds)),
     ylim = range(c(test_data$mpg, test_preds)))
abline(a = 0, b = 1, col = "red", lty = 2, lwd = 2)  # Ideal 45-degree line
```

![](figures/actual-vs-predicted-1.png)<!-- -->
