#11/12/2026
# ============================================================================
# ADM12 Foundation of Data Science using R
# Experiment 10 - Arrays and Matrix Algebra for Regression and PCA
# Data: UCBAdmissions, longley, state.x77 (all built into R)
# ============================================================================
cat("EXPERIMENT 10 - Arrays and Matrix Algebra for Regression and PCA\n")
cat("================================================================\n\n")

# ---- Step 1: a 3-D array - UCB admissions and Simpson's paradox ----
A <- UCBAdmissions
cat("[1] UCBAdmissions: dim =", dim(A), "\n"); print(dimnames(A))
cat("\nSlice for department A:\n"); print(A[, , "A"])
overall<- apply(A, c(1, 2), sum)
cat("\nSummed over departments (margins Admit x Gender):\n"); print(overall)
overall_rate <- overall["Admitted", ] / colSums(overall)
cat("Overall admission rate:\n"); print(round(overall_rate, 3))
dept_rate <- apply(A, c(2, 3), function(v) v["Admitted"] / sum(v))
cat("\nAdmission rate by department (apply over margins Gender x Dept):\n")
print(round(dept_rate, 3))
cat("Departments where women had the higher rate:",
    paste(colnames(dept_rate)[dept_rate["Female", ] > dept_rate["Male", ]], collapse = ", "), "\n")
applicants<- apply(A, c(2, 3), sum)
cat("\nApplicants by gender and department (women applied mostly to C-F):\n"); print(applicants)
B <- aperm(A, c(3, 2, 1))
cat("aperm() reorders dimensions: dim =", dim(B), "| names =", names(dimnames(B)), "\n")
barplot(dept_rate, beside = TRUE, col = c("steelblue", "salmon"), ylim = c(0, 1),
        legend.text = TRUE, args.legend = list(x = "topright", bty = "n"),
        xlab = "Department", ylab = "Admission rate",
        main = sprintf("Overall: men %.0f%%, women %.0f%% - yet women lead in 4 of 6 departments",
                       100 * overall_rate["Male"], 100 * overall_rate["Female"]))

# ---- Step 2: regression from the normal equations ----
y <- longley$Employed
X <- cbind(Intercept = 1, as.matrix(longley[, names(longley) != "Employed"]))
beta_ne <- solve(crossprod(X), crossprod(X, y))
beta_lm <- coef(lm(Employed ~ ., data = longley))
cat("\n[2] longley:", nrow(X), "years,", ncol(X) - 1, "predictors\n")
print(round(data.frame(normal_equations = beta_ne[, 1], lm = beta_lm), 8))
cat("Largest absolute difference:", signif(max(abs(beta_ne - beta_lm)), 3), "\n")

# ---- Step 3: QR decomposition and conditioning ----
qrX<- qr(X)
beta_qr <- qr.coef(qrX, y)
cat("\n[3] QR rank:", qrX$rank, "| max |QR - lm| =", signif(max(abs(beta_qr - beta_lm)), 3), "\n")
cat("Condition number of X     :", format(kappa(X, exact = TRUE), big.mark = ","), "\n")
cat("Condition number of X'X   :", format(kappa(crossprod(X), exact = TRUE), big.mark = ","),
    " (squared - this is why the normal equations lose precision)\n")
cat("Predictor correlations above 0.95:\n")
cm <- cor(longley[, -7]); cm[upper.tri(cm, diag = TRUE)] <- NA
hi<- which(abs(cm) > 0.95, arr.ind = TRUE)
print(data.frame(var1 = rownames(cm)[hi[, 1]], var2 = colnames(cm)[hi[, 2]],
                 r = round(cm[hi], 4)))
Xr <- X; Xr[, c("GNP.deflator", "GNP", "Unemployed", "Armed.Forces", "Population")] <-
  signif(Xr[, c("GNP.deflator", "GNP", "Unemployed", "Armed.Forces", "Population")], 3)
beta_r <- qr.coef(qr(Xr), y)
cat("\nEffect of rounding the economic predictors to 3 significant digits:\n")
print(round(data.frame(original = beta_qr, rounded = beta_r,
                       pct_change = 100 * (beta_r - beta_qr) / abs(beta_qr)), 4))

# ---- Step 4: PCA by hand with eigen() ----
Z <- scale(state.x77)
S <- cov(Z)
e <- eigen(S)
var_exp <- e$values / sum(e$values)
cat("\n[4] PCA of state.x77 (50 states x 8 indicators)\n")
cat("Eigenvalues:", round(e$values, 4), "\n")
print(round(rbind(proportion = var_exp, cumulative = cumsum(var_exp)), 4))
loadings<- e$vectors; dimnames(loadings) <- list(colnames(Z), paste0("PC", 1:8))
cat("Loadings of PC1 and PC2:\n"); print(round(loadings[, 1:2], 3))
scores<- Z %*% loadings
pc<- prcomp(state.x77, scale. = TRUE)
cat("Matches prcomp (up to sign): loadings", isTRUE(all.equal(abs(unname(pc$rotation)), abs(unname(loadings)))),
    "| scores", isTRUE(all.equal(abs(unname(pc$x)), abs(unname(scores)))), "\n")
cat("States with the highest PC1 scores:\n"); print(round(head(sort(scores[, 1], decreasing = TRUE), 5), 3))
par(mfrow = c(1, 2))
plot(var_exp, type = "b", pch = 19, xlab = "Component", ylab = "Proportion of variance",
     main = "Scree plot (eigen)")
biplot(pc, cex = c(0.55, 0.8), main = "Biplot of state.x77")
par(mfrow = c(1, 1))

# ---- Step 5: rank-2 approximation with svd() ----
sv<- svd(Z)
Z2 <- sv$u[, 1:2] %*% diag(sv$d[1:2]) %*% t(sv$v[, 1:2])
kept<- sum(sv$d[1:2]^2) / sum(sv$d^2)
cat("\n[5] Singular values:", round(sv$d, 3), "\n")
cat(sprintf("Rank-2 approximation keeps %.1f%% of the total variation\n", 100 * kept))
cat("Same as PC1 + PC2 variance from eigen():", round(cumsum(var_exp)[2], 4), "\n")
cat(sprintf("Relative Frobenius error ||Z - Z2|| / ||Z|| = %.4f\n",
            norm(Z - Z2, "F") / norm(Z, "F")))
cat("Original vs rank-2 values for three states (scaled Income, Illiteracy, Murder):\n")
cols<- c("Income", "Illiteracy", "Murder"); rows <- c("Alaska", "Texas", "Iowa")
orig_vs_rank2 <- data.frame(state = rep(rows, each = length(cols)), variable = rep(cols, length(rows)),
                            original = as.vector(t(Z[rows, cols])),
                            rank2 = as.vector(t(Z2[match(rows, rownames(Z)), match(cols, colnames(Z))])))
print(orig_vs_rank2, digits = 3, row.names = FALSE)

