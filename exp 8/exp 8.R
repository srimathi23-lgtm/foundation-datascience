# 9/12/2026
# Experiment 8: K-Means Clustering and Evaluation of Clustering Models

# Set random seed
set.seed(123)

# 1. Create Customer Dataset
Income <- c(15,16,17,18,20,19,21,45,48,50,52,47,49,51,85,88,90,92,87,95)

Spending <- c(80,75,85,78,82,76,79,50,45,52,48,55,47,50,15,20,12,18,22,10)

cust <- data.frame(
  Customer = 1:20,
  Income = Income,
  Spending = Spending
)

cat("Customer Dataset:\n")
print(cust)

# 2. Scale the Variables
X <- scale(cust[, c("Income", "Spending")])

cat("\nScaled Data:\n")
print(round(X, 3))

# 3. Elbow Method
wss <- sapply(1:6, function(k) {
  kmeans(X, centers = k, nstart = 25)$tot.withinss
})

cat("\nTotal within-cluster SS for k = 1 to 6:\n")
print(round(wss, 3))

# 4. Silhouette Evaluation
if (!requireNamespace("cluster", quietly = TRUE)) {
  install.packages("cluster")
}

library(cluster)

cat("\nAverage Silhouette Width:\n")

silhouette_results <- numeric(4)

for (k in 2:5) {
  km_temp <- kmeans(X, centers = k, nstart = 25)
  s <- mean(silhouette(km_temp$cluster, dist(X))[, 3])
  
  silhouette_results[k - 1] <- s
  
  cat("k =", k, ":", round(s, 3), "\n")
}

# 5. Final K-Means Model with k = 3
km <- kmeans(X, centers = 3, nstart = 25)

cust$Cluster <- km$cluster

cat("\nFinal K-Means Model:\n")
print(km)

# 6. Cluster Sizes
cat("\nCluster Sizes:\n")
print(km$size)

# 7. Cluster Centres in Original Units
centers <- aggregate(
  cbind(Income, Spending) ~ Cluster,
  data = cust,
  FUN = mean
)

cat("\nCluster Centres (Original Units):\n")
print(centers)

# 8. Between SS / Total SS
cat("\nBetween_SS / Total_SS:",
    round(km$betweenss / km$totss * 100, 2), "%\n")

# 9. Cluster Membership
cat("\nCluster Membership:\n")

print(
  cust[order(cust$Cluster),
       c("Customer", "Cluster")]
)

# 10. Display Graphs Directly in RStudio

# Set two graphs side by side
par(mfrow = c(1, 2))

# Graph 1: Elbow Method
plot(
  1:6,
  wss,
  type = "b",
  pch = 19,
  col = "blue",
  lwd = 2,
  xlab = "Number of Clusters (k)",
  ylab = "Total Within-Cluster SS",
  main = "Elbow Method"
)

# Graph 2: K-Means Clustering
plot(
  cust$Income,
  cust$Spending,
  col = cust$Cluster,
  pch = 19,
  cex = 1.3,
  xlab = "Annual Income",
  ylab = "Spending Score",
  main = "K-Means Clusters (k = 3)"
)

# Mark Cluster Centres
points(
  centers$Income,
  centers$Spending,
  pch = 8,
  cex = 2,
  lwd = 2
)

# Add Legend
legend(
  "topright",
  legend = paste("Cluster", 1:3),
  col = 1:3,
  pch = 19,
  cex = 0.8
)

# Reset Graph Layout
par(mfrow = c(1, 1))

cat("\nExperiment 8 Completed Successfully!\n")
