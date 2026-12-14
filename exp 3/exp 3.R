# 5/12/2026
# Experiment 3: Exploratory Data Analysis
emp <- data.frame(
  Age        = c(23,25,27,28,30,32,34,35,38,40,42,45,48,50,55),
  Experience = c(1,2,3,4,6,8,9,10,13,15,17,20,22,25,30),
  Salary     = c(28,30,34,36,42,48,50,54,62,68,74,80,86,92,250)  # in thousands
)
str(emp)
summary(emp)

# Mode function
get_mode <- function(x) as.numeric(names(which.max(table(x))))
cat("\nMean   :", mean(emp$Salary), "\n")
cat("Median :", median(emp$Salary), "\n")
cat("Mode   :", get_mode(emp$Salary), "(all values occur once, so first value is shown)\n")

# Spread
cat("\nRange    :", range(emp$Salary), "\n")
cat("Variance :", round(var(emp$Salary), 2), "\n")
cat("Std. Dev :", round(sd(emp$Salary), 2), "\n")
q <- quantile(emp$Salary); print(q)
cat("IQR      :", IQR(emp$Salary), "\n")

# Outliers by 1.5 x IQR rule
lower <- q[2] - 1.5 * IQR(emp$Salary)
upper <- q[4] + 1.5 * IQR(emp$Salary)
cat("\nLower fence:", lower, "| Upper fence:", upper, "\n")
cat("Outliers   :", emp$Salary[emp$Salary < lower | emp$Salary > upper], "\n")
cat("boxplot.stats outliers:", boxplot.stats(emp$Salary)$out, "\n")

# Correlation
cat("\nCor(Experience, Salary):", round(cor(emp$Experience, emp$Salary), 3), "\n")
print(round(cor(emp), 3))

# Shape
cat("\nMean > Median:", mean(emp$Salary) > median(emp$Salary), "-> right (positive) skew\n")
