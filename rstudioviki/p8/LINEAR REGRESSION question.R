LINEAR REGRESSION COMPLETE 
# ==============================================================================

# ------------------------------------------------------------------------------
# QUESTION 1: EDUCATION VS INCOME
# PROBLEM: A researcher wants to know if years of education (x) can predict 
# annual income in thousands (y). 
# Data: Years of Education = (10, 12, 14, 16, 18, 20)
# Data: Annual Income = (35, 45, 55, 70, 85, 100)
# ------------------------------------------------------------------------------
# Define variables
edu <- c(10, 12, 14, 16, 18, 20)
income <- c(35, 45, 55, 70, 85, 100)

# Create Linear Model (lm)
model1 <- lm(income ~ edu)

cat("--- QUESTION 1: EDUCATION VS INCOME --- \n")
print(summary(model1))

# Hypothesis Printing Logic
# Extract p-value for the slope (2nd row, 4th column of coefficients table)
p_val1 <- summary(model1)$coefficients[2,4]

if(p_val1 < 0.05) {
  cat("RESULT: H1 - Education significantly predicts Income.\n\n")
} else {
  cat("RESULT: H0 - No significant relationship found.\n\n")
}


# ------------------------------------------------------------------------------
# QUESTION 2: ADVERTISING VS SALES
# PROBLEM: A retail company tracks its monthly advertising spend in lakhs (x) 
# and total sales in lakhs (y) to see if there is a linear relationship.
# Data: Ads = (1, 2, 3, 4, 5)
# Data: Sales = (15, 25, 30, 45, 50)
# ------------------------------------------------------------------------------
ads <- c(1, 2, 3, 4, 5)
sales <- c(15, 25, 30, 45, 50)

model2 <- lm(sales ~ ads)

cat("--- QUESTION 2: ADVERTISING VS SALES --- \n")
print(summary(model2))

p_val2 <- summary(model2)$coefficients[2,4]

if(p_val2 < 0.05) {
  cat("RESULT: H1 - Advertising spend significantly increases Sales.\n\n")
} else {
  cat("RESULT: H0 - Advertising has no significant effect on Sales.\n\n")
}


# ------------------------------------------------------------------------------
# QUESTION 3: CAR AGE VS RESALE PRICE
# PROBLEM: A car dealer wants to predict the resale price of a car (y) in 
# thousands based on its age (x) in years.
# Data: Age = (1, 3, 5, 7, 9)
# Data: Price = (900, 700, 500, 350, 200)
# ------------------------------------------------------------------------------
age <- c(1, 3, 5, 7, 9)
price <- c(900, 700, 500, 350, 200)

model3 <- lm(price ~ age)

cat("--- QUESTION 3: CAR AGE VS PRICE --- \n")
print(summary(model3))

p_val3 <- summary(model3)$coefficients[2,4]

if(p_val3 < 0.05) {
  cat("RESULT: H1 - Car age significantly affects Price (Negative Correlation).\n\n")
} else {
  cat("RESULT: H0 - Age does not significantly predict Price.\n\n")
}


# ------------------------------------------------------------------------------
# QUESTION 4: STUDY HOURS VS EXAM SCORE
# PROBLEM: A teacher analyzes if the number of hours a student studies (x) 
# directly impacts their final exam score (y).
# Data: Hours = (2, 4, 6, 8, 10)
# Data: Score = (40, 55, 65, 80, 95)
# ------------------------------------------------------------------------------
hours <- c(2, 4, 6, 8, 10)
score <- c(40, 55, 65, 80, 95)

model4 <- lm(score ~ hours)

cat("--- QUESTION 4: STUDY HOURS VS EXAM SCORE --- \n")
print(summary(model4))

p_val4 <- summary(model4)$coefficients[2,4]

if(p_val4 < 0.05) {
  cat("RESULT: H1 - Study hours significantly predict Exam Scores.\n\n")
} else {
  cat("RESULT: H0 - No significant relationship between study and scores.\n\n")
}


# ------------------------------------------------------------------------------
# QUESTION 5: TEMPERATURE VS ICE CREAM SALES
# PROBLEM: An ice cream shop owner wants to predict how many units (y) 
# will be sold based on the daily temperature in Celsius (x).
# Data: Temp = (20, 25, 30, 35, 40)
# Data: Units = (50, 80, 110, 150, 200)
# ------------------------------------------------------------------------------
temp <- c(20, 25, 30, 35, 40)
units <- c(50, 80, 110, 150, 200)

model5 <- lm(units ~ temp)

cat("--- QUESTION 5: TEMPERATURE VS ICE CREAM SALES --- \n")
print(summary(model5)

p_val5 <- summary(model5)$coefficients[2,4]

if(p_val5 < 0.05) {
  cat("RESULT: H1 - Temperature significantly predicts Ice Cream Sales.\n\n")
} else {
  cat("RESULT: H0 - Temperature does not significantly affect Sales.\n\n")
}

# ------------------------------------------------------------------------------
# VISUALIZATION (Example for Question 4)
# ------------------------------------------------------------------------------
plot(hours, score, main="Linear Regression: Hours vs Score", 
     xlab="Study Hours", ylab="Exam Score", pch=19, col="blue")
abline(model4, col="red", lwd=2) # Adds the line of best fit