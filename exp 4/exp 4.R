# 7/12/2026 
# Graphs
par(mfrow = c(2, 3))

# 1. Histogram
h <- hist(students$Marks,
          breaks = seq(20, 100, by = 10),
          right = FALSE,
          col = "skyblue",
          main = "Histogram of Marks",
          xlab = "Marks",
          ylab = "Frequency")

# Frequency Polygon
lines(c(h$mids[1] - 5, h$mids, tail(h$mids, 1) + 5),
      c(0, h$counts, 0),
      type = "b",
      col = "red")

# 2. Bar Chart
barplot(table(students$Department),
        col = c("tomato", "gold", "seagreen"),
        main = "Students per Department",
        xlab = "Department",
        ylab = "Count")

# 3. Pie Chart
g <- table(students$Grade)

pie(g,
    labels = paste0(names(g), " (",
                    round(100 * g / sum(g)), "%)"),
    col = rainbow(length(g)),
    main = "Grade Distribution")

# 4. Box Plot
boxplot(Marks ~ Department,
        data = students,
        col = c("tomato", "gold", "seagreen"),
        main = "Marks by Department",
        xlab = "Department",
        ylab = "Marks")

# 5. Scatter Plot
plot(students$Attendance, students$Marks,
     pch = 19,
     col = "purple",
     main = "Marks vs Attendance",
     xlab = "Attendance (%)",
     ylab = "Marks")

abline(lm(Marks ~ Attendance, data = students),
       col = "black")

# 6. Ogive (Cumulative Frequency)
cum_freq <- c(0, cumsum(h$counts))

upper_limits <- h$breaks

plot(upper_limits,
     cum_freq,
     type = "b",
     pch = 19,
     col = "darkgreen",
     lwd = 2,
     main = "Ogive (Cumulative Frequency)",
     xlab = "Upper Class Limit",
     ylab = "Cumulative Frequency")

# Reset Graph Layout
par(mfrow = c(1, 1))
