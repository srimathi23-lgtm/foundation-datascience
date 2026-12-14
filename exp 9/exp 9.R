# 9/12/2026
# ============================================================================
# ADM12 Foundation of Data Science using R
# Experiment 9 - Ordered and Unordered Factors in Statistical Models
# Data: diamonds (ggplot2), housing (MASS), mtcars (base R)
# ============================================================================
suppressPackageStartupMessages({ library(ggplot2); library(MASS); library(nnet) })
cat("EXPERIMENT 9 - Ordered and Unordered Factors in Statistical Models\n")
cat("==================================================================\n\n")
dm<- as.data.frame(diamonds)

# ---- Step 1: inspect, relevel and collapse factors; band a number ----
cat("[1] Factor columns in diamonds:\n")
for (v in c("cut", "color", "clarity"))
  cat(sprintf("  %-8s ordered = %s | levels: %s\n", v, is.ordered(dm[[v]]),
              paste(levels(dm[[v]]), collapse = " < ")))
cut_u <- factor(dm$cut, ordered = FALSE)
cut_u <- relevel(cut_u, ref = "Ideal")
cat("\nUnordered copy of cut, reference level moved to 'Ideal':", levels(cut_u), "\n")
clarity3 <- dm$clarity
levels(clarity3) <- list(Low = c("I1", "SI2", "SI1"), Mid = c("VS2", "VS1"),
                         High = c("VVS2", "VVS1", "IF"))
cat("Clarity collapsed into 3 levels:\n"); print(table(clarity3))
carat_band <- cut(dm$carat, breaks = c(0, 0.5, 1, 1.5, 2, Inf), right = FALSE,
                  labels = c("<0.5", "0.5-1", "1-1.5", "1.5-2", "2+"))
cat("Carat weight banded with cut():\n"); print(table(carat_band))
cat("\nMedian price by cut and carat band:\n")
print(tapply(dm$price, list(dm$cut, carat_band), median))

# ---- Step 2: how factors become model columns ----
lv<- data.frame(cut = factor(levels(dm$cut), levels = levels(dm$cut), ordered = TRUE))
cat("\n[2] model.matrix for the 5 cut levels\n")
cat("Polynomial contrasts (default for ordered factors):\n")
print(round(model.matrix(~ cut, lv), 3))
cat("Treatment contrasts (dummy variables, first level = baseline):\n")
print(model.matrix(~ cut, lv, contrasts.arg = list(cut = "contr.treatment")))
cat("Sum-to-zero contrasts (effects relative to the grand mean):\n")
print(model.matrix(~ cut, lv, contrasts.arg = list(cut = "contr.sum")))

# ---- Step 3: same model, three contrast schemes ----
form<- log(price) ~ log(carat) + cut + color + clarity
schemes<- list(polynomial = "contr.poly", treatment = "contr.treatment", sum = "contr.sum")
fits<- lapply(schemes, function(s)
  lm(form, data = dm, contrasts = list(cut = s, color = s, clarity = s)))
cat("\n[3] Coefficients for cut under each scheme:\n")
for (s in names(fits)) {
  cf <- coef(fits[[s]]); cat(" ", s, ":\n"); print(round(cf[grep("^cut", names(cf))], 4))
}
cat("R-squared:", sapply(fits, function(f) round(summary(f)$r.squared, 5)), "\n")
cat("Fitted values identical across schemes:",
    isTRUE(all.equal(fitted(fits$polynomial), fitted(fits$treatment))) &&
      isTRUE(all.equal(fitted(fits$treatment), fitted(fits$sum))), "\n")
cat("Treatment coding: 'Ideal' cut costs", round(100 * (exp(coef(fits$treatment)["cutIdeal"]) - 1), 1),
    "% more than 'Fair' at the same carat, colour and clarity.\n")
boxplot(log(price) ~ cut, data = dm, col = "lightblue", ylab = "log(price)",
        main = "log(price) by cut (raw, not adjusted for carat)")

# ---- Step 4: ordinal model for housing satisfaction ----
cat("\n[4] Housing survey:", sum(housing$Freq), "tenants in", nrow(housing), "cells\n")
cat("Sat is ordered:", is.ordered(housing$Sat), "| levels:", levels(housing$Sat), "\n")
plr<- polr(Sat ~ Infl + Type + Cont, weights = Freq, data = housing, Hess = TRUE)
print(summary(plr))
or<- exp(cbind(OR = coef(plr), suppressMessages(confint(plr))))
cat("Odds ratios with 95% CI (OR > 1 = higher satisfaction more likely):\n"); print(round(or, 3))
newd<- expand.grid(Infl = levels(housing$Infl), Type = "Tower", Cont = "High")
cat("\nPredicted satisfaction probabilities, tower block tenants with high contact:\n")
print(cbind(newd, round(predict(plr, newd, type = "probs"), 3)))
mn<- multinom(Sat ~ Infl + Type + Cont, weights = Freq, data = housing, trace = FALSE)
cat("\nAIC - proportional odds:", round(AIC(plr), 2), "| multinomial:", round(AIC(mn), 2), "\n")
cat("Parameters - proportional odds:", length(coef(plr)) + length(plr$zeta),
    "| multinomial:", length(coef(mn)), "\n")
lr<- deviance(plr) - deviance(mn); dfd <- length(coef(mn)) - (length(coef(plr)) + length(plr$zeta))
cat(sprintf("Likelihood-ratio test: chi-sq = %.2f, df = %d, p = %.4f\n", lr, dfd,
            pchisq(lr, dfd, lower.tail = FALSE)))

# ---- Step 5: two common factor pitfalls ----
cyl_f <- factor(mtcars$cyl)
cat("\n[5] Pitfall 1 - numbers stored as a factor (mtcars$cyl):\n")
cat("  levels:", levels(cyl_f), "\n")
cat("  as.numeric(cyl_f)[1:6]               :", as.numeric(cyl_f)[1:6], " <- level codes!\n")
cat("  as.numeric(as.character(cyl_f))[1:6] :", as.numeric(as.character(cyl_f))[1:6], "\n")
cat("  mean wrong:", mean(as.numeric(cyl_f)), "| mean right:", mean(as.numeric(as.character(cyl_f))), "\n")
sub<- subset(dm, cut %in% c("Ideal", "Premium"))
cat("Pitfall 2 - unused levels after subsetting to Ideal and Premium:\n")
print(table(sub$cut))
cat("After droplevels():\n"); print(table(droplevels(sub)$cut))
