# 15/12/26
# experiment 20
# Display all three graphs in RStudio Plots tab

par(mfrow = c(1, 3),
    mar = c(4.3, 4.35, 2.7, 0.7),
    mgp = c(2.5, 0.75, 0),
    las = 1)

plot(eda$Temp, eda$Ozone,
     main = "Ozone vs Temperature",
     xlab = "Temperature (F)",
     ylab = "Ozone (ppb)",
     pch = 19, col = "#15607A")

plot(eda$Solar.R, eda$Ozone,
     main = "Ozone vs Solar Radiation",
     xlab = "Solar radiation (langley)",
     ylab = "Ozone (ppb)",
     pch = 19, col = "#15607A")

hist(eda$Ozone,
     main = "Ozone Distribution",
     xlab = "Ozone (ppb)",
     col = "#80B6C8",
     border = "white")