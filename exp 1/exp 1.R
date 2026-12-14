# 5/12/2026
# Experiment 1: Introduction, Applications and Process of Data Science
# Stage 1: Problem definition
cat("Stage 1 - Problem definition: Does attendance affect student marks?\n")

# Stage 2: Data collection (data typed in as vectors)
Roll_No    <- 101:110
Name       <- c("Asha","Bala","Charan","Divya","Eswar","Farah","Gopal","Hema","Imran","Janani")
Department <- c("CSE","IT","CSE","ECE","IT","CSE","ECE","IT","ECE","CSE")
Attendance <- c(92, 78, 85, 60, 95, 70, 55, 88, 65, 98)
Marks      <- c(81, 55, 68, 32, 90, 47, 28, 74, 39, 93)
students <- data.frame(Roll_No, Name, Department, Attendance, Marks)
cat("Stage 2 - Data collection: data frame with", nrow(students), "students created\n\n")

# Inspect the data
str(students)
head(students, 3)
dim(students)
names(students)
summary(students)

# Stage 3: Data cleaning / preparation (derived columns)
students$Result           <- ifelse(students$Marks >= 40, "Pass", "Fail")
students$Attendance_Level <- ifelse(students$Attendance >= 75, "High", "Low")
cat("\nStage 3 - Data cleaning: added Result and Attendance_Level columns\n")
print(students)

# Stage 4: Exploration
cat("\nStage 4 - Exploration: summary tables\n")
print(table(students$Result))
print(aggregate(Marks ~ Department, data = students, FUN = mean))
print(tapply(students$Marks, students$Attendance_Level, mean))
cat("Correlation (Attendance, Marks):", round(cor(students$Attendance, students$Marks), 3), "\n")

# Stage 5: Interpretation
cat("\nStage 5 - Interpretation: students with High attendance score higher on average\n")
