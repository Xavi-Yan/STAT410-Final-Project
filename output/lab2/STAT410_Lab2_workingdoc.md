---
title: "Lab 2 Working Document"
author: "[YOUR NAME HERE]"
output: pdf_document
date: "9/16/2026"
fontsize: 10pt
geometry: margin=0.8in
---




``` r
hours <- c(1, 2, 3, 3, 4, 5, 5, 6, 7, 7, 8, 9)
score <- c(50, 55, 58, 62, 65, 68, 70, 75, 78, 80, 85, 90)
```

# Section A

### Exercise A.1: Means and centered sums


``` r
n <- length(hours)
x_bar <- mean(hours)
y_bar <- mean(score)
Sxx <- sum((hours - x_bar)^2)
Sxy <- sum((hours - x_bar) * (score - y_bar))
c(n = n, x_bar = x_bar, y_bar = y_bar, Sxx = Sxx, Sxy = Sxy)
```

```
##        n    x_bar    y_bar      Sxx      Sxy 
##  12.0000   5.0000  69.6667  68.0000 336.0000
```

The mean study time is 5 hours and the mean exam score is 69.6667 points.
The centered sums are $S_{xx}=68$ and $S_{xy}=336$.

### Exercise A.2: OLS estimates by hand


``` r
beta1_hat <- Sxy / Sxx
beta0_hat <- y_bar - beta1_hat * x_bar
c(intercept = beta0_hat, slope = beta1_hat)
```

```
## intercept     slope 
##  44.96078   4.94118
```

The fitted line is $\widehat{\mathrm{score}}=44.9608+4.9412\,\mathrm{hours}$.
Each additional hour studied is associated with an estimated 4.9412-point
increase in mean exam score.

\newpage

### Exercise A.3: Scatterplot and hand-fit line


``` r
plot(hours, score, main = "Score vs. hours studied: hand-fit line",
     xlab = "Hours studied", ylab = "Exam score (points)",
     pch = 19, col = "gray30")
abline(a = beta0_hat, b = beta1_hat, col = "blue", lwd = 2)
```



\begin{center}\includegraphics{output/lab2/figures/A.3-1} \end{center}

\newpage

### Exercise A.4: Compare with lm()


``` r
model_A <- lm(score ~ hours)
coef(model_A)
```

```
## (Intercept)       hours 
##    44.96078     4.94118
```

``` r
all.equal(unname(coef(model_A)), c(beta0_hat, beta1_hat))
```

```
## [1] TRUE
```

``` r
plot(hours, score, main = "Hand-fit line and lm() line",
     xlab = "Hours studied", ylab = "Exam score (points)",
     pch = 19, col = "gray30")
abline(beta0_hat, beta1_hat, col = "blue", lwd = 2)
abline(model_A, col = "red", lty = 2, lwd = 2)
legend("topleft", c("Hand-fit", "lm()"),
       col = c("blue", "red"), lty = c(1, 2), lwd = 2, bty = "n")
```



\begin{center}\includegraphics{output/lab2/figures/A.4-1} \end{center}

The coefficients agree to numerical precision, so the two lines overlap.

\newpage

### Exercise A.5: Residuals and orthogonality


``` r
fitted_A <- fitted(model_A)
residuals_A <- resid(model_A)
data.frame(hours, score, fitted = fitted_A, residual = residuals_A)
```

```
##    hours score  fitted   residual
## 1      1    50 49.9020  0.0980392
## 2      2    55 54.8431  0.1568627
## 3      3    58 59.7843 -1.7843137
## 4      3    62 59.7843  2.2156863
## 5      4    65 64.7255  0.2745098
## 6      5    68 69.6667 -1.6666667
## 7      5    70 69.6667  0.3333333
## 8      6    75 74.6078  0.3921569
## 9      7    78 79.5490 -1.5490196
## 10     7    80 79.5490  0.4509804
## 11     8    85 84.4902  0.5098039
## 12     9    90 89.4314  0.5686275
```

``` r
c(sum_residuals = sum(residuals_A),
  sum_hours_times_residuals = sum(hours * residuals_A))
```

```
##             sum_residuals sum_hours_times_residuals 
##              -1.11022e-16               8.88178e-16
```

``` r
c(residuals_match = isTRUE(all.equal(residuals_A, score - fitted_A)),
  sum_e_zero = abs(sum(residuals_A)) < 1e-10,
  sum_xe_zero = abs(sum(hours * residuals_A)) < 1e-10)
```

```
## residuals_match      sum_e_zero     sum_xe_zero 
##            TRUE            TRUE            TRUE
```

Both sums are zero up to floating-point rounding, as required by the
normal equations for least squares with an intercept. Residuals are
orthogonal to the constant vector and the predictor vector.

\newpage

### Exercise A.6: Residual diagnostic plots


``` r
old_par <- par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))
plot(fitted_A, residuals_A, main = "Residuals vs. fitted",
     xlab = "Fitted score (points)", ylab = "Residual (points)", pch = 19)
abline(h = 0, lty = 2, col = "gray50")
plot(hours, residuals_A, main = "Residuals vs. hours",
     xlab = "Hours studied", ylab = "Residual (points)", pch = 19)
abline(h = 0, lty = 2, col = "gray50")
```



\begin{center}\includegraphics{output/lab2/figures/residual-plots-1} \end{center}

``` r
par(old_par)
```

**Written response:** The residuals lie on both sides of zero without a clear
curved trend or funnel shape. They are not perfectly patternless: several
small positive residuals form a slightly rising sequence, while three
negative residuals occur at 3, 5, and 7 hours. There is no strong systematic
curvature, but only 12 observations provide limited evidence about model
assumptions. The two plots have the same arrangement because fitted scores
are a linear function of hours.

\newpage

### Exercise A.7: Reading the coefficient table


``` r
summary_A <- summary(model_A)
summary_A
```

```
## 
## Call:
## lm(formula = score ~ hours)
## 
## Residuals:
##    Min     1Q Median     3Q    Max 
## -1.784 -0.314  0.304  0.466  2.216 
## 
## Coefficients:
##             Estimate Std. Error t value Pr(>|t|)    
## (Intercept)   44.961      0.807    55.7  8.4e-14 ***
## hours          4.941      0.146    33.9  1.2e-11 ***
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## Residual standard error: 1.2 on 10 degrees of freedom
## Multiple R-squared:  0.991,	Adjusted R-squared:  0.991 
## F-statistic: 1.15e+03 on 1 and 10 DF,  p-value: 1.17e-11
```

``` r
slope_A <- summary_A$coefficients["hours", ]
slope_A[c("Std. Error", "t value", "Pr(>|t|)")]
```

```
##  Std. Error     t value    Pr(>|t|) 
## 1.45680e-01 3.39181e+01 1.17371e-11
```

**Written response:** In the coefficient table, I read the **hours** row.
The **Std. Error** column gives 0.14568,
the **t value** column gives 33.9181, and the
**Pr(>|t|)** column gives 1.174e-11.
This is the two-sided test of a zero population slope with $n-2=10$
degrees of freedom.

### Exercise A.8: Confidence interval for the slope

The formula is $\hat\beta_1 \pm t_{0.975,n-2}s/\sqrt{S_{xx}}$.


``` r
s_A <- summary_A$sigma
alpha <- 0.05
t_crit <- qt(1 - alpha / 2, df = n - 2)
se_slope <- s_A / sqrt(Sxx)
ci_slope_manual <- beta1_hat + c(-1, 1) * t_crit * se_slope
ci_slope_R <- confint(model_A, "hours", level = 0.95)
rbind(manual = ci_slope_manual, confint = as.numeric(ci_slope_R))
```

```
##            [,1]    [,2]
## manual  4.61658 5.26577
## confint 4.61658 5.26577
```

``` r
all.equal(ci_slope_manual, as.numeric(ci_slope_R))
```

```
## [1] TRUE
```

Both methods give the 95% confidence interval **(4.6166, 5.2658)** points
per additional hour studied. Under the regression assumptions, we are 95%
confident that the population mean score increases by between 4.6166 and
5.2658 points per additional study hour.

\newpage

### Exercise A.9: ANOVA decomposition, R-squared, and F


``` r
SST <- sum((score - y_bar)^2)
SSR <- sum((fitted_A - y_bar)^2)
SSE <- sum(residuals_A^2)
R2_manual <- SSR / SST
MSR <- SSR / 1
MSE <- SSE / (n - 2)
F_manual <- MSR / MSE
c(SST = SST, SSR = SSR, SSE = SSE, R_squared = R2_manual,
  MSR = MSR, MSE = MSE, F = F_manual)
```

```
##         SST         SSR         SSE   R_squared         MSR         MSE 
## 1674.666667 1660.235294   14.431373    0.991383 1660.235294    1.443137 
##           F 
## 1150.434783
```

``` r
all.equal(SST, SSR + SSE)
```

```
## [1] TRUE
```

``` r
all.equal(R2_manual, 1 - SSE / SST)
```

```
## [1] TRUE
```

``` r
anova_A <- anova(model_A)
anova_A
```

```
## Analysis of Variance Table
## 
## Response: score
##           Df Sum Sq Mean Sq F value   Pr(>F)    
## hours      1 1660.2  1660.2    1150 1.17e-11 ***
## Residuals 10   14.4     1.4                     
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

``` r
c(SSR_matches = isTRUE(all.equal(SSR, anova_A["hours", "Sum Sq"])),
  SSE_matches = isTRUE(all.equal(SSE, anova_A["Residuals", "Sum Sq"])),
  R2_matches = isTRUE(all.equal(R2_manual, summary_A$r.squared)),
  F_matches = isTRUE(all.equal(F_manual, anova_A["hours", "F value"])))
```

```
## SSR_matches SSE_matches  R2_matches   F_matches 
##        TRUE        TRUE        TRUE        TRUE
```

**Written response:** The decomposition is
$1674.6667 = 1660.2353 + 14.4314$, up to rounding.
In `anova(model_A)`, the **hours / Sum Sq** entry is SSR, and
**Residuals / Sum Sq** is SSE. Their sum is SST, which is not printed as
a separate total row. The **Mean Sq** entries are MSR and MSE, and the
**hours / F value** entry is their ratio,
$F = 1150.4348$, with 1 and 10 degrees of freedom.

$R^2 = 0.991383$ is not printed in the ANOVA table;
it appears as **Multiple R-squared** in `summary(model_A)`.
About 99.14% of the observed variation in exam
scores is explained by the fitted linear relationship with hours studied.

\newpage

### Exercise A.10: Confidence and prediction intervals at one point

The worksheet does not specify a numerical target, so I use
**$x_0=5$ hours** and a **95%** confidence level. For this target,

$$SE_{\mathrm{mean}}=s\sqrt{\frac{1}{n}+\frac{(x_0-\bar{x})^2}{S_{xx}}},
\qquad
SE_{\mathrm{pred}}=s\sqrt{1+\frac{1}{n}+\frac{(x_0-\bar{x})^2}{S_{xx}}}.$$

Each interval is $\hat{y}(x_0)\pm t_{0.975,n-2}SE$, using its corresponding
standard error.


``` r
x0 <- 5
y_hat0 <- beta0_hat + beta1_hat * x0
se_mean0 <- s_A * sqrt(1 / n + (x0 - x_bar)^2 / Sxx)
se_pred0 <- s_A * sqrt(1 + 1 / n + (x0 - x_bar)^2 / Sxx)
ci_manual <- y_hat0 + c(-1, 1) * t_crit * se_mean0
pi_manual <- y_hat0 + c(-1, 1) * t_crit * se_pred0
ci_R <- predict(model_A, data.frame(hours = x0),
                interval = "confidence", level = 0.95)
pi_R <- predict(model_A, data.frame(hours = x0),
                interval = "prediction", level = 0.95)
intervals_A <- rbind(
  CI_manual = c(fit = y_hat0, lwr = ci_manual[1], upr = ci_manual[2]),
  CI_predict = ci_R[1, ],
  PI_manual = c(fit = y_hat0, lwr = pi_manual[1], upr = pi_manual[2]),
  PI_predict = pi_R[1, ])
intervals_A
```

```
##                fit     lwr     upr
## CI_manual  69.6667 68.8940 70.4394
## CI_predict 69.6667 68.8940 70.4394
## PI_manual  69.6667 66.8807 72.4526
## PI_predict 69.6667 66.8807 72.4526
```

``` r
c(CI_matches = isTRUE(all.equal(ci_manual, unname(ci_R[1, 2:3]))),
  PI_matches = isTRUE(all.equal(pi_manual, unname(pi_R[1, 2:3]))))
```

```
## CI_matches PI_matches 
##       TRUE       TRUE
```

The predicted score is **69.6667 points**. The 95% confidence interval for
the population mean score among students studying 5 hours is
**(68.8940, 70.4394)** points. The 95% prediction interval for one new
student studying 5 hours is **(66.8807, 72.4526)** points. The manual
calculations agree with `predict()`.

\newpage

### Exercise A.11: Visualize confidence and prediction bands


``` r
x_grid <- seq(min(hours), max(hours), length.out = 100)
new_A <- data.frame(hours = x_grid)
ci_band <- predict(model_A, new_A, interval = "confidence", level = 0.95)
pi_band <- predict(model_A, new_A, interval = "prediction", level = 0.95)
plot(hours, score, main = "Confidence and prediction bands",
     xlab = "Hours studied", ylab = "Exam score (points)", pch = 19,
     ylim = range(c(score, pi_band)))
matlines(x_grid, ci_band, col = "blue", lty = c(1, 2, 2), lwd = 1.5)
matlines(x_grid, pi_band[, c("lwr", "upr")],
         col = "red", lty = 2, lwd = 1.5)
legend("topleft", c("Fitted line", "95% CI (mean)", "95% PI (new student)"),
       col = c("blue", "blue", "red"), lty = c(1, 2, 2),
       lwd = 1.5, bty = "n")
```



\begin{center}\includegraphics{output/lab2/figures/A.11-1} \end{center}

**Written response:** The prediction band is wider everywhere. Both
intervals account for uncertainty in the estimated mean line, but a
prediction interval also includes the individual variation of a new
student's score around that line. This is the extra $1$ inside the square
root of $SE_{\mathrm{pred}}$. Both bands are narrowest at the mean study
time, 5 hours, and widen toward the ends of the observed range, as expected
from the Week 3 formulas.

\newpage

# Section B


``` r
data(trees)
```

### Exercise B.1: Explore the data


``` r
str(trees)
```

```
## 'data.frame':	31 obs. of  3 variables:
##  $ Girth : num  8.3 8.6 8.8 10.5 10.7 10.8 11 11 11.1 11.2 ...
##  $ Height: num  70 65 63 72 81 83 66 75 80 75 ...
##  $ Volume: num  10.3 10.3 10.2 16.4 18.8 19.7 15.6 18.2 22.6 19.9 ...
```

``` r
summary(trees)
```

```
##      Girth          Height       Volume    
##  Min.   : 8.3   Min.   :63   Min.   :10.2  
##  1st Qu.:11.1   1st Qu.:72   1st Qu.:19.4  
##  Median :12.9   Median :76   Median :24.2  
##  Mean   :13.2   Mean   :76   Mean   :30.2  
##  3rd Qu.:15.2   3rd Qu.:80   3rd Qu.:37.3  
##  Max.   :20.6   Max.   :87   Max.   :77.0
```

``` r
plot(Volume ~ Girth, data = trees,
     main = "Cherry tree volume vs. girth",
     xlab = "Girth (inches)", ylab = "Volume (cubic feet)", pch = 19)
```



\begin{center}\includegraphics{output/lab2/figures/B.1-1} \end{center}

**Written response:** There are 31 trees. Volume and Girth have a strong
positive association: trees with larger girth generally have greater
volume. The relationship is roughly linear over the observed range,
although there is some upward curvature, especially at larger girths.
A straight line is a useful approximation, but may not capture the entire
shape. Despite its name, `Girth` records trunk diameter in inches, as
specified in the dataset description.

\newpage

### Exercise B.2: Fit the model and interpret coefficients


``` r
model_B <- lm(Volume ~ Girth, data = trees)
coef(model_B)
```

```
## (Intercept)       Girth 
##   -36.94346     5.06586
```

``` r
range(trees$Girth)
```

```
## [1]  8.3 20.6
```

**Written response:** The fitted equation is
$\widehat{\mathrm{Volume}}=-36.9435+5.0659\,\mathrm{Girth}$.
The intercept is **-36.9435 cubic feet**, and the slope is
**5.0659 cubic feet per inch**. Each additional inch of girth is associated
with an estimated 5.0659-cubic-foot increase in mean timber volume.
This describes an association rather than establishing causation.

The intercept represents the predicted mean volume at zero girth. It is
not scientifically meaningful here: zero is outside the observed range
of 8.3 to 20.6 inches, and a negative timber volume is physically
impossible. The intercept positions the line within the observed range.

### Exercise B.3: Is Girth a significant predictor?

The hypotheses are $H_0:\beta_1=0$ (no linear association between Girth
and mean Volume) versus $H_1:\beta_1\ne0$ (a linear association).
I use a significance level of $\alpha=0.05$.


``` r
summary_B <- summary(model_B)
summary_B
```

```
## 
## Call:
## lm(formula = Volume ~ Girth, data = trees)
## 
## Residuals:
##    Min     1Q Median     3Q    Max 
## -8.065 -3.107  0.152  3.495  9.587 
## 
## Coefficients:
##             Estimate Std. Error t value Pr(>|t|)    
## (Intercept)  -36.943      3.365   -11.0  7.6e-12 ***
## Girth          5.066      0.247    20.5  < 2e-16 ***
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## Residual standard error: 4.25 on 29 degrees of freedom
## Multiple R-squared:  0.935,	Adjusted R-squared:  0.933 
## F-statistic:  419 on 1 and 29 DF,  p-value: <2e-16
```

``` r
slope_B <- summary_B$coefficients["Girth", ]
slope_B[c("t value", "Pr(>|t|)")]
```

```
##     t value    Pr(>|t|) 
## 2.04783e+01 8.64433e-19
```

**Written response:** The slope test gives
$t = 20.4783$ with 29 degrees of freedom and
$p = 8.644e-19$.
Because $p<0.05$, I reject $H_0$. Under the simple linear regression
assumptions, there is strong evidence of a positive linear association
between girth and mean timber volume in the population represented
by these black cherry trees.

\newpage

### Exercise B.4: Confidence interval for the slope


``` r
ci_slope_B <- confint(model_B, "Girth", level = 0.95)
ci_slope_B
```

```
##         2.5 % 97.5 %
## Girth 4.55991 5.5718
```

**Written response:** The 95% confidence interval is
**(4.5599, 5.5718) cubic feet per additional inch of girth**.
Under the regression assumptions, we are 95% confident that the
population mean timber volume increases by between 4.5599 and 5.5718
cubic feet for each additional inch of girth. This interval concerns the
population slope, not the volume of an individual tree.

### Exercise B.5: R-squared and the ANOVA/F table


``` r
anova_B <- anova(model_B)
anova_B
```

```
## Analysis of Variance Table
## 
## Response: Volume
##           Df Sum Sq Mean Sq F value Pr(>F)    
## Girth      1   7582    7582   419.4 <2e-16 ***
## Residuals 29    524      18                   
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

``` r
R2_B <- summary_B$r.squared
F_B <- anova_B["Girth", "F value"]
t_B <- unname(slope_B["t value"])
c(R_squared = R2_B, F = F_B, t_squared = t_B^2)
```

```
## R_squared         F t_squared 
##   0.93532 419.36028 419.36028
```

``` r
all.equal(F_B, t_B^2)
```

```
## [1] TRUE
```

**Written response:** The ANOVA F test compares the model containing
Girth with an intercept-only model. It tests the same null hypothesis
$H_0:\beta_1=0$ as the slope t test. The statistic is
$F = 419.3603$, with **1 numerator degree of freedom** and
**29 denominator degrees of freedom**; its p-value is
8.644e-19.
Thus, I reject the null hypothesis at the 5% level: adding Girth
significantly improves the linear model relative to an intercept alone.

$R^2 = 0.93532$, so about
**93.53%** of the observed variation in timber volume
is explained by the fitted linear relationship with girth. With one
predictor and an intercept, the overall F test and the two-sided slope
t test are equivalent; the calculation confirms $F=t^2$ to numerical
precision.

\newpage

### Exercise B.6: Mean response vs. prediction interval


``` r
new_tree <- data.frame(Girth = 14)
ci_14 <- predict(model_B, new_tree,
                 interval = "confidence", level = 0.95)
pi_14 <- predict(model_B, new_tree,
                 interval = "prediction", level = 0.95)
rbind(mean_volume_CI = ci_14[1, ], new_tree_PI = pi_14[1, ])
```

```
##                    fit     lwr     upr
## mean_volume_CI 33.9785 32.3710 35.5861
## new_tree_PI    33.9785 25.1349 42.8222
```

``` r
c(CI_width = ci_14[1, "upr"] - ci_14[1, "lwr"],
  PI_width = pi_14[1, "upr"] - pi_14[1, "lwr"])
```

```
## CI_width PI_width 
##  3.21505 17.68724
```

**Written response:** At Girth = 14 inches, the predicted volume is
**33.9785 cubic feet**.

- The **95% confidence interval for mean volume** is
  **(32.3710, 35.5861) cubic feet**. We are 95% confident that the
  population mean volume of trees with 14-inch girth lies in this interval,
  under the model assumptions.
- The **95% prediction interval for one new tree's volume** is
  **(25.1349, 42.8222) cubic feet**. This is a prediction interval for
  an individual new tree with 14-inch girth.

The prediction interval is wider because it includes both uncertainty
in the estimated mean volume and tree-to-tree variation around that
mean. The confidence interval includes only uncertainty in the mean.

\newpage

### Exercise B.7: Visualize the fit and both bands


``` r
girth_grid <- data.frame(
  Girth = seq(min(trees$Girth), max(trees$Girth), length.out = 100))
ci_band_B <- predict(model_B, girth_grid,
                     interval = "confidence", level = 0.95)
pi_band_B <- predict(model_B, girth_grid,
                     interval = "prediction", level = 0.95)
plot(Volume ~ Girth, data = trees,
     main = "Cherry tree volume vs. girth, with interval bands",
     xlab = "Girth (inches)", ylab = "Volume (cubic feet)", pch = 19,
     ylim = range(c(trees$Volume, pi_band_B)))
matlines(girth_grid$Girth, ci_band_B,
         col = "blue", lty = c(1, 2, 2), lwd = 1.5)
matlines(girth_grid$Girth, pi_band_B[, c("lwr", "upr")],
         col = "red", lty = 2, lwd = 1.5)
# Extra credit: predicted volume and its 95% PI at Girth = 14.
segments(14, pi_14[1, "lwr"], 14, pi_14[1, "upr"],
         col = "darkgreen", lwd = 2)
points(14, pi_14[1, "fit"], col = "darkgreen", pch = 19, cex = 1.2)
legend("topleft",
       c("Fitted line", "95% CI (mean)", "95% PI (new tree)",
         "Prediction and PI at 14 in"),
       col = c("blue", "blue", "red", "darkgreen"),
       lty = c(1, 2, 2, 1), pch = c(NA, NA, NA, 19),
       lwd = c(1.5, 1.5, 1.5, 2), bty = "n", cex = 0.8)
```



\begin{center}\includegraphics{output/lab2/figures/B.7-1} \end{center}

The red prediction limits lie outside the blue confidence limits.
The dark-green point and segment show the prediction and prediction
interval from B.6, completing the extra-credit component.
