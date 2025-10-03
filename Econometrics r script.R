# Load required packages
install.packages("tidyverse")
library(ggplot2)
install.packages("lmtest")
install.packages("sandwich")
library(sandwich)
library(lmtest)

# Import dataset
library(readxl)
health <- read_excel("C:/Users/pc/Downloads/health_small.xlsx")
health_1995 <- subset(health,YEAR== 1995)
# 1a) Plot DALE as a function of GDPC
plot(health_1995$GDPC, health_1995$DALE,
     xlab = "GDP per capita (USD)", ylab = "DALE",
     main = "DALE vs GDPC")

# Plot DALE as a function of log(GDPC)
plot(log(health_1995$GDPC), health_1995$DALE,
     xlab = "log(GDP per capita)", ylab = "DALE",
     main = "DALE vs log(GDPC)")

# 1b) OLS regression
model1 <- lm(DALE ~ log(GDPC), data = health_1995)
summary(model1)

# 1c) Scatterplot of residuals vs log(GDPC)
plot(log(health_1995$GDPC), residuals(model1),
     xlab = "log(GDP per capita)", ylab = "Residuals",
     main = "Residuals vs log(GDPC)")
abline(h = 0, col = "red")

# 1d) Usual and robust standard errors
coeftest(model1) # Usual standard errors)
coeftest(model1, vcov = vcovHC(model1, type = "HC1"))  # robust SE

# 1g) 95% confidence interval for log(GDPC)
confint(model1, level = 0.95)

# 1h) Significance test at 1% level (p-value)
coeftest(model1)

# 1i) Plot regression line on the logarithmic plot
plot(log(health_1995$GDPC), health_1995$DALE,
     xlab = "log(GDP per capita)", ylab = "DALE",
     main = "DALE vs log(GDPC) with regression line")
abline(model1, col = "blue", lwd = 2)

# 2a) Quadratic model
model2 <- lm(DALE ~ GDPC + I(GDPC^2), data = health_1995)
summary(model2)

# 2b) Partial effect at GDPC = 9000 (surname G-P)
gdpc_value <- 14000
partial_effect <- coef(model2)["GDPC"] + 2 * coef(model2)["I(GDPC^2)"] * gdpc_value
partial_effect

# 3a) Model with log(GDPC) and GINI
model3 <- lm(DALE ~ log(GDPC) + GINI, data = health_1995)
summary(model3)
