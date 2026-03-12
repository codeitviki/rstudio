# ==============================================================================
# PRACTICAL 9: LINEAR REGRESSION ANALYSIS (LEAST SQUARES METHOD)
# NAME: PRINCE MANDAL [cite: 353]
# CLASS: SYIT [cite: 355]
# ==============================================================================

# ------------------------------------------------------------------------------
# QUESTION 1: BASIC COORDINATE TREND ANALYSIS
# Problem: Given a set of seven observations for x (1 to 7) and y (0.5 to 5.5), 
# develop a linear regression model. Plot the original coordinates and the 
# resulting trend line. Manually calculate SSE, SSR, and R-squared [cite: 360-382].
# ------------------------------------------------------------------------------

# Step 1: Input Data [cite: 360-361]
x1 = c(1, 2, 3, 4, 5, 6, 7)
y1 = c(0.5, 2.5, 2, 4, 3.5, 6, 5.5)

# Step 2: Create Linear Model and view summary [cite: 362-363]
model1 = lm(y1 ~ x1)
summary(model1) [cite: 421]

# Step 3: Finding the trend values (Predicted Y) [cite: 371-372]
x_df1 = data.frame(x = x1) [cite: 369]
pred_y1 = predict(model1, x_df1) [cite: 372]

# Step 4: Plotting trend line [cite: 374-375]
plot(x1, pred_y1, type = "o", main = "Trend Line: Example 1") [cite: 450]

# Step 5: Manual Calculation of Error Metrics [cite: 380-397]
SSE1 = sum((y1 - pred_y1)^2) [cite: 381]
SSR1 = sum((pred_y1 - mean(y1))^2) [cite: 388]
SST1 = SSR1 + SSE1 [cite: 392]
cat("R-Squared (Ex 1):", SSR1 / SST1, "\n") [cite: 397]


# ------------------------------------------------------------------------------
# QUESTION 2: PHYSICAL MEASUREMENT (HEIGHT VS WEIGHT)
# Problem: A dataset contains height (x) and weight (y) values for 7 individuals. 
# Perform a regression analysis to determine the relationship, visualize 
# using ggplot2, and verify the R-squared accuracy [cite: 481-512].
# ------------------------------------------------------------------------------

# Step 1: Input Physical Data [cite: 551-552]
x2 = c(60, 62, 67, 70, 71, 72, 75)
y2 = c(140, 155, 159, 179, 192, 200, 212)

# Step 2: Build Model and Predict [cite: 553, 584]
model2 = lm(y2 ~ x2)
pred_y2 = predict(model2, data.frame(x = x2)) [cite: 623]

# Step 3: Visualization using ggplot2 [cite: 644-655]
library(ggplot2) [cite: 644]
data_plot = data.frame(x = x2, y = y2)
ggplot(data_plot, aes(x = x, y = y)) +
  geom_point(size = 3, color = "red") + 
  geom_smooth(method = "lm", se = FALSE, color = "blue") + 
  labs(title = "Linear Regression: Height vs Weight", x = "Height", y = "Weight") [cite: 653-655]

# Step 4: Verify Accuracy [cite: 601, 609]
SSE2 = sum((y2 - pred_y2)^2) [cite: 597]
SSR2 = sum((pred_y2 - mean(y2))^2) [cite: 601]
cat("R-Squared (Ex 2):", SSR2 / (SSR2 + SSE2), "\n") [cite: 609]


# ------------------------------------------------------------------------------
# QUESTION 3: ACADEMIC PERFORMANCE PREDICTION
# Problem: A study tracks study hours (x) and exam scores (y) for 7 students. 
# Predict the scores based on hours studied.
# Data: x(2,4,5,7,8,10,12), y(45,58,65,72,80,88,95).
# ------------------------------------------------------------------------------
x3 = c(2, 4, 5, 7, 8, 10, 12)
y3 = c(45, 58, 65, 72, 80, 88, 95)

model3 = lm(y3 ~ x3)
pred_y3 = predict(model3, data.frame(x = x3))

SSE3 = sum((y3 - pred_y3)^2)
SSR3 = sum((pred_y3 - mean(y3))^2)
cat("Q3 R-Squared:", SSR3 / (SSR3 + SSE3), "\n")


# ------------------------------------------------------------------------------
# QUESTION 4: ADVERTISING IMPACT ON SALES
# Problem: Determine if monthly advertising spend (x) increases sales (y). 
# Data: x(10,15,20,25,30,35,40), y(100,125,140,165,180,210,230).
# ------------------------------------------------------------------------------
x4 = c(10, 15, 20, 25, 30, 35, 40)
y4 = c(100, 125, 140, 165, 180, 210, 230)

model4 = lm(y4 ~ x4)
pred_y4 = predict(model4, data.frame(x = x4))

SSE4 = sum((y4 - pred_y4)^2)
SSR4 = sum((pred_y4 - mean(y4))^2)
cat("Q4 R-Squared:", SSR4 / (SSR4 + SSE4), "\n")


# ------------------------------------------------------------------------------
# QUESTION 5: WORK EXPERIENCE AND SALARY
# Problem: Predict annual salary based on years of experience. 
# Data: x(1,3,5,6,8,10,12), y(30,45,60,65,85,100,120).
# ------------------------------------------------------------------------------
x5 = c(1, 3, 5, 6, 8, 10, 12)
y5 = c(30, 45, 60, 65, 85, 100, 120)

model5 = lm(y5 ~ x5)
pred_y5 = predict(model5, data.frame(x = x5))

SSE5 = sum((y5 - pred_y5)^2)
SSR5 = sum((pred_y5 - mean(y5))^2)
cat("Q5 R-Squared:", SSR5 / (SSR5 + SSE5), "\n")