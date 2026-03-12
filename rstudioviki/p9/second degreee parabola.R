# ==============================================================================
# NAME: PRINCE MANDAL
# CLASS: SYIT
# PRACTICAL 10: WORKING WITH SECOND DEGREE PARABOLA (QUADRATIC REGRESSION)
# ==============================================================================

# ------------------------------------------------------------------------------
# QUESTION 1: BASIC COORDINATE TREND ANALYSIS
# Problem: Given a set of five observations for x (0, 1, 2, 3, 4) and 
# y (1, 3, 4, 5, 6), fit a second-degree parabola to determine the 
# non-linear trend and calculate the R-squared accuracy. [cite: 347-350]
# ------------------------------------------------------------------------------
x1 <- c(0, 1, 2, 3, 4)
y1 <- c(1, 3, 4, 5, 6)

# Fit Quadratic Regression Model [cite: 352-353]
model1 <- lm(y1 ~ x1 + I(x1^2)) 
summary(model1)

# Scatter plot and Regression Curve [cite: 356-357, 377-378]
plot(x1, y1, col = "blue", main = "Second Degree Parabola", xlab = "x values", ylab = "y values")
lines(x1, predict(model1), col = "red")

# ------------------------------------------------------------------------------
# QUESTION 2: QUADRATIC MODEL WITH SEQUENCE DATA
# Problem: Use a sequence of x (2, 4, 6, 8, 10) and y (1, 2, 3, 4, 5) to 
# fit a quadratic model and create a smooth, high-resolution regression 
# curve for visualization. [cite: 394-397]
# ------------------------------------------------------------------------------
x2 <- c(2, 4, 6, 8, 10)
y2 <- c(1, 2, 3, 4, 5)

# Fit Quadratic Model [cite: 399-401, 404]
model2 <- lm(y2 ~ x2 + I(x2^2))
summary(model2)

# Scatter plot with filled points [cite: 407-420]
plot(x2, y2, col = "blue", main = "Second Degree Parabola", 
     xlab = "x values", ylab = "y values", pch = 16)

# Create smooth curve using a sequence of 100 points [cite: 422-426]
x_seq <- seq(min(x2), max(x2), length.out = 100)
y_pred <- predict(model2, newdata = data.frame(x2 = x_seq))
lines(x_seq, y_pred, col = "red", lwd = 2) [cite: 427-431]

# ------------------------------------------------------------------------------
# QUESTION 3: SALARY PREDICTION (CSV DATASET CREATION & ANALYSIS)
# Problem: Create a dataframe for Experience and Salary, save it as 'emp.csv', 
# read it back, and model the accelerating trend using a second-degree 
# parabola. [cite: 482-487]
# ------------------------------------------------------------------------------
# Part A: Create the 'emp.csv' file [cite: 484]
emp_data <- data.frame(
  EXPERIENCE = c(2, 5, 8, 10, 12, 15, 20, 22, 24, 30),
  SALARY = c(15000, 25000, 48000, 65000, 90000, 110000, 200000, 450000, 500000, 600000)
)
write.csv(emp_data, "emp.csv", row.names = FALSE)

# Part B: Read the file and process variables [cite: 484-486]
data_csv <- read.csv("emp.csv") 
x3 <- data_csv$EXPERIENCE
y3 <- data_csv$SALARY

# Part C: Fit model and Plot [cite: 487-494]
model3 <- lm(y3 ~ x3 + I(x3^2))
summary(model3)

plot(x3, y3, main = "second degree parabola", xlab = "Experience In Years", ylab = "salary")
ord <- order(x3) # Order x to ensure a smooth line connection [cite: 495-496]
lines(x3[ord], predict(model3)[ord], col = "red")

# ------------------------------------------------------------------------------
# QUESTION 4: CAR PERFORMANCE (INBUILT 'CARS' DATASET)
# Problem: Analyze the relationship between 'speed' and 'stopping distance' 
# using a quadratic fit on the inbuilt cars dataset. [cite: 522-529]
# ------------------------------------------------------------------------------
data(cars)
x4 <- cars$speed
y4 <- cars$dist

# Fit Parabola model [cite: 528-529]
model4 <- lm(y4 ~ x4 + I(x4^2))
summary(model4)

# Plotting the inbuilt data results [cite: 530-537]
plot(x4, y4, main = "second degree parabola", xlab = "speed", ylab = "stopping distance")
lines(x4, predict(model4), col = "blue")

# ------------------------------------------------------------------------------
# QUESTION 5: MILEAGE VS HORSEPOWER (INBUILT 'MTCARS' DATASET)
# Problem: Fit a second-degree parabola to model how horsepower (hp) changes 
# relative to mileage (mpg) using the mtcars dataset. [cite: 566-574]
# ------------------------------------------------------------------------------
data(mtcars)
x5 <- mtcars$mpg
y5 <- mtcars$hp

# Fit Parabola model [cite: 573-574]
model5 <- lm(y5 ~ x5 + I(x5^2))
summary(model5)

# Plotting with a blue regression curve [cite: 576-583]
plot(x5, y5, main = "second degree parabola", xlab = "Mileage per gallon", ylab = "Horsepower")
# Sorting is required for mtcars because mpg values are not sequential
ord5 <- order(x5)
lines(x5[ord5], predict(model5)[ord5], col = "blue")