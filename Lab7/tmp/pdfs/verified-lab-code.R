knitr::opts_chunk$set(
  echo = TRUE, error = FALSE, message = FALSE,
  fig.width = 6.5, fig.height = 4, fig.align = "center",
  out.width = "100%"
)
options(width = 78, digits = 9)
# One-time package installation, if needed:
# install.packages(c("rmarkdown", "knitr", "car"))
library(car)
data("mtcars")
data("longley")

car_full <- lm(mpg ~ wt + hp + am + wt:am, data = mtcars)
summary(car_full)
round(coef(car_full)[c("wt", "hp", "am", "wt:am")], 6)

weight_slopes <- c(
  Automatic = unname(coef(car_full)["wt"]),
  Manual = unname(coef(car_full)["wt"] + coef(car_full)["wt:am"])
)
round(weight_slopes, 6)

car_reduced <- lm(mpg ~ wt + hp, data = mtcars)
transmission_test <- anova(car_reduced, car_full)
transmission_test


fitted_mpg <- fitted(car_full)
ordinary_residuals <- resid(car_full)
standardized_residuals <- rstandard(car_full)

par(mfrow = c(1, 2), mar = c(4.2, 4.2, 2.5, 1))
plot(fitted_mpg, ordinary_residuals, pch = 19, col = "steelblue4",
     xlab = "Fitted mpg", ylab = "Residual (mpg)",
     main = "Residuals versus fitted")
abline(h = 0, lty = 2, col = "gray40")
lines(lowess(fitted_mpg, ordinary_residuals), col = "firebrick", lwd = 2)
qqnorm(standardized_residuals, pch = 19, col = "steelblue4",
       main = "Normal QQ plot", ylab = "Standardized residual")
qqline(standardized_residuals, col = "firebrick", lwd = 2)
large <- which(abs(standardized_residuals) > 2)
round(cbind(Residual = ordinary_residuals[large],
            Standardized = standardized_residuals[large]), 3)

partial_wt <- resid(car_full) + coef(car_full)["wt"] * mtcars$wt
plot(mtcars$wt, partial_wt, pch = ifelse(mtcars$am == 1, 17, 16),
     col = ifelse(mtcars$am == 1, "firebrick", "steelblue4"),
     xlab = "Weight (1,000 lbs)", ylab = "Partial residual for wt",
     main = "Component-plus-residual plot for weight")
abline(a = 0, b = coef(car_full)["wt"], lty = 2, lwd = 2)
lines(lowess(mtcars$wt, partial_wt), col = "darkgreen", lwd = 2)
legend("topright", c("Automatic", "Manual", "Linear wt component", "LOWESS"),
       col = c("steelblue4", "firebrick", "black", "darkgreen"),
       pch = c(16, 17, NA, NA), lty = c(NA, NA, 2, 1), bty = "n", cex = 0.8)

longley_predictors <- subset(longley, select = -Employed)
predictor_cor <- cor(longley_predictors)
knitr::kable(predictor_cor, digits = 4, booktabs = TRUE,
             caption = "Correlations among the six longley predictors")

high_cor <- which(upper.tri(predictor_cor) & abs(predictor_cor) > 0.95,
                  arr.ind = TRUE)
high_cor_pairs <- data.frame(
  Predictor_1 = rownames(predictor_cor)[high_cor[, 1]],
  Predictor_2 = colnames(predictor_cor)[high_cor[, 2]],
  Correlation = predictor_cor[high_cor]
)
knitr::kable(high_cor_pairs, digits = 4, booktabs = TRUE,
             caption = "Predictor pairs with absolute correlation above 0.95")

longley_full <- lm(Employed ~ ., data = longley)
summary(longley_full)

vif_full <- car::vif(longley_full)
knitr::kable(data.frame(Predictor = names(vif_full),
                       VIF = unname(vif_full)),
             digits = 2, booktabs = TRUE,
             caption = "VIFs for the full longley model")

longley_reduced1 <- lm(
  Employed ~ GNP + Unemployed + Armed.Forces + Year, data = longley
)
vif_reduced1 <- car::vif(longley_reduced1)
round(vif_reduced1, 2)

worst_predictor <- names(which.max(vif_reduced1))
worst_predictor
longley_reduced2 <- update(longley_reduced1, . ~ . - Year)
vif_reduced2 <- car::vif(longley_reduced2)
round(vif_reduced2, 2)
