# 11/12/2026
# ============================================================================
# ADM12 Foundation of Data Science using R
# Experiment 12 - Maximum Likelihood, Distribution Fitting and Statistical Tests
# Data: discoveries, chickwts (built into R); groundbeef (fitdistrplus)
# ============================================================================
suppressPackageStartupMessages({ library(MASS); library(fitdistrplus); library(boot) })
cat("EXPERIMENT 12 - Maximum Likelihood, Distribution Fitting and Statistical Tests\n")
cat("=============================================================================\n\n")

# ---- Step 1: Poisson model for yearly discoveries ----
x <- as.vector(discoveries)
lambda<- mean(x)
cat("[1] Great discoveries per year, 1860-1959:", length(x), "years\n")
cat(sprintf("Mean = %.2f, variance = %.2f (Poisson expects them to be equal)\n", lambda, var(x)))
k <- 0:max(x)
obs<- table(factor(x, levels = k))
expd<- length(x) * dpois(k, lambda)
oe<- round(rbind(observed = as.vector(obs), expected = expd), 1); colnames(oe) <- k
cat("Years with 0, 1, 2, ... discoveries:\n"); print(oe)
cat(sprintf("P(more than 6 discoveries in a year) = %.4f\n", ppois(6, lambda, lower.tail = FALSE)))
cat(sprintf("P(no discovery in a year)            = %.4f\n", dpois(0, lambda)))
cat("90% of years have at most", qpois(0.9, lambda), "discoveries\n")
set.seed(12); sim <- rpois(1000, lambda)
cat(sprintf("Simulated 1000 Poisson years: mean = %.2f, variance = %.2f\n", mean(sim), var(sim)))
bins<- c(0, 1, 2, 3, 4, 5, Inf)                     # group the tail so expected >= 5
obs_b <- table(cut(x, bins - 0.5, right = FALSE))
p_b <- diff(ppois(c(-1, 0, 1, 2, 3, 4), lambda)); p_b <- c(p_b, 1 - sum(p_b))
chi<- sum((as.vector(obs_b) - length(x) * p_b)^2 / (length(x) * p_b))
dfree<- length(p_b) - 1 - 1                         # one parameter estimated
cat(sprintf("Chi-square goodness of fit: X2 = %.2f, df = %d, p = %.4f\n",
            chi, dfree, pchisq(chi, dfree, lower.tail = FALSE)))
barplot(rbind(as.vector(obs), expd), beside = TRUE, names.arg = k,
        col = c("steelblue", "grey80"), legend.text = c("observed", "Poisson expected"),
        args.legend = list(bty = "n"), xlab = "Discoveries in a year", ylab = "Years",
        main = "Discoveries per year vs Poisson model")

# ---- Step 2: maximum likelihood for the gamma distribution with optim() ----
data(groundbeef, package = "fitdistrplus")
s <- groundbeef$serving
cat("\n[2] Ground-beef serving sizes (g):", length(s), "servings\n"); print(summary(s))
negll<- function(par) -sum(dgamma(s, shape = par[1], rate = par[2], log = TRUE))
start<- c(shape = mean(s)^2 / var(s), rate = mean(s) / var(s))   # method of moments
opt<- optim(start, negll, method = "L-BFGS-B", lower = c(1e-6, 1e-6), hessian = TRUE)
se<- sqrt(diag(solve(opt$hessian)))
cat("Method-of-moments start:", round(start, 4), "\n")
cat("optim() estimates:\n")
print(round(cbind(estimate = opt$par, std_error = se), 5))
cat("Maximised log-likelihood:", round(-opt$value, 3), "| converged:", opt$convergence == 0, "\n")
fd<- fitdistr(s, "gamma", start = as.list(start), lower = c(1e-6, 1e-6))
cat("MASS::fitdistr check:\n"); print(fd)

# ---- Step 3: compare gamma, Weibull and log-normal fits ----
f_gamma <- fitdist(s, "gamma"); f_weib <- fitdist(s, "weibull"); f_lnorm <- fitdist(s, "lnorm")
fits<- list(f_gamma, f_weib, f_lnorm); nm <- c("gamma", "Weibull", "log-normal")
gof<- gofstat(fits, fitnames = nm)
cat("\n[3] Goodness of fit:\n")
print(round(rbind(AIC = gof$aic, BIC = gof$bic, KS_statistic = gof$ks), 4))
cat("KS test decision:\n"); print(gof$kstest)
cat("Best by AIC:", names(which.min(gof$aic)), "\n")
par(mfrow = c(1, 2))
denscomp(fits, legendtext = nm, main = "Histogram and fitted densities", xlab = "serving (g)")
qqcomp(fits, legendtext = nm, main = "Q-Q plot")
par(mfrow = c(1, 1))

# ---- Step 4: bootstrap confidence interval for the median ----
set.seed(12)
b <- boot(s, statistic = function(d, i) median(d[i]), R = 2000)
cat("\n[4] Sample median:", median(s), "g | bootstrap SE:", round(sd(b$t), 3), "\n")
print(boot.ci(b, type = c("perc", "bca")))
hist(b$t, breaks = 30, col = "lightblue", main = "Bootstrap distribution of the median",
     xlab = "Median serving size (g)")
abline(v = median(s), lwd = 2, col = "red")

# ---- Step 5: one-way ANOVA, assumptions and Kruskal-Wallis ----
cat("\n[5] Chick weights by feed:\n")
print(aggregate(weight ~ feed, data = chickwts, FUN = function(w) c(n = length(w), mean = round(mean(w), 1), sd = round(sd(w), 1))))
fit<- aov(weight ~ feed, data = chickwts)
print(summary(fit))
cat("Normality of residuals:\n"); print(shapiro.test(residuals(fit)))
cat("Equal variances:\n"); print(bartlett.test(weight ~ feed, data = chickwts))
tk<- TukeyHSD(fit)$feed
cat("Tukey HSD - significant pairs (adjusted p < 0.05):\n")
print(round(tk[tk[, "p adj"] < 0.05, ], 4))
cat("Non-parametric check:\n"); print(kruskal.test(weight ~ feed, data = chickwts))
boxplot(weight ~ feed, data = chickwts, col = "wheat", ylab = "Weight after 6 weeks (g)",
        main = "Chick weight by feed supplement")
