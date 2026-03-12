# ==============================================================================
# NAME: PRINCE MANDAL
# CLASS: SYIT
# SUBJECT: SR - HYPOTHESIS TESTING PRACTICE
# ==============================================================================

# ------------------------------------------------------------------------------
# QUESTION 1: SINGLE MEAN TEST (Z-TEST)
# PROBLEM: A bottled juice company claims that the average amount of juice in 
# each bottle is 500 ml. A quality inspector selects a sample of 40 bottles 
# and finds the average amount to be 492 ml. The population standard deviation 
# is known to be 20 ml. Test the claim at the 5% level of significance.
# ------------------------------------------------------------------------------
# Given Data
mu <- 500         # Population mean (Claimed)
n1 <- 40          # Sample size
x_bar <- 492      # Sample mean
sigma <- 20       # Population standard deviation
alpha <- 0.05     # Significance level

# Hypotheses:
# H0: mu = 500 (Claim is correct)
# H1: mu != 500 (Claim is incorrect)

# Calculate Z-statistic
z_stat1 <- (x_bar - mu) / (sigma / sqrt(n1))

# Calculate P-value (Two-tailed)
p_value1 <- 2 * pnorm(abs(z_stat1), lower.tail = FALSE)

cat("--- Q1: SINGLE MEAN TEST (Z-TEST) --- \n")
cat("Z-Statistic:", z_stat1, "\n")
cat("P-Value:", p_value1, "\n")
if(p_value1 < alpha) {
  cat("Result: Reject Null Hypothesis. The claim is incorrect.\n\n")
} else {
  cat("Result: Fail to Reject Null Hypothesis. The claim is correct.\n\n")
}

# ------------------------------------------------------------------------------
# QUESTION 2: SINGLE POPULATION PROPORTION TEST
# PROBLEM: A mobile phone company claims that 80% of its customers are satisfied 
# with the battery life of their phones. A survey of 200 customers shows that 
# 150 customers are satisfied. Test whether the company’s claim is correct 
# at the 5% significance level.
# ------------------------------------------------------------------------------
# Given Data
P_claimed <- 0.80  # Claimed population proportion
n2 <- 200          # Sample size
satisfied <- 150   # Number of successes
p_hat <- satisfied / n2 # Sample proportion (0.75)

# Hypotheses:
# H0: P = 0.80
# H1: P != 0.80

# Calculate Z-statistic for proportion
z_prop <- (p_hat - P_claimed) / sqrt((P_claimed * (1 - P_claimed)) / n2)

# Calculate P-value
p_value2 <- 2 * pnorm(abs(z_prop), lower.tail = FALSE)

cat("--- Q2: SINGLE PROPORTION TEST --- \n")
cat("Z-Statistic:", z_prop, "\n")
cat("P-Value:", p_value2, "\n")
if(p_value2 < 0.05) {
  cat("Result: Reject Null Hypothesis. The claim is incorrect.\n\n")
} else {
  cat("Result: Fail to Reject Null Hypothesis. The claim is correct.\n\n")
}

# ------------------------------------------------------------------------------
# QUESTION 3: TWO POPULATION PROPORTION TEST
# PROBLEM: A university is comparing the success rate of students in online 
# classes and classroom classes. 
# Online: 72 Passed out of 100 | Classroom: 65 Passed out of 90.
# Test whether the success rate differs between the two methods at the 5% level.
# ------------------------------------------------------------------------------
# Given Data
success_vec <- c(72, 65) # Successes for Online, Classroom
total_vec <- c(100, 90)  # Totals for Online, Classroom

# Hypotheses:
# H0: P1 = P2 (Success rates are the same)
# H1: P1 != P2 (Success rates differ)

# Using R's built-in prop.test
# correct = FALSE disables Yates' continuity correction for a standard Z-test
test3 <- prop.test(success_vec, total_vec, conf.level = 0.95, correct = FALSE)

cat("--- Q3: TWO PROPORTION TEST --- \n")
print(test3)
cat("\n")

# ------------------------------------------------------------------------------
# QUESTION 4: TWO MEAN TEST (INDEPENDENT T-TEST)
# PROBLEM: A gym trainer wants to compare weight loss results of two diet plans.
# Plan A: Mean=6kg, SD=1.8, n=18 | Plan B: Mean=5kg, SD=2.1, n=16.
# Test whether the average weight loss differs at the 5% level of significance.
# ------------------------------------------------------------------------------
# Given Data
mean_a <- 6; sd_a <- 1.8; n_a <- 18
mean_b <- 5; sd_b <- 2.1; n_b <- 16

# Hypotheses:
# H0: mu_a = mu_b (No difference)
# H1: mu_a != mu_b (Difference exists)

# Manual T-statistic calculation (since we don't have raw vectors)
se_diff <- sqrt((sd_a^2 / n_a) + (sd_b^2 / n_b))
t_stat4 <- (mean_a - mean_b) / se_diff

# Degrees of freedom (using the smaller n-1 as a conservative estimate)
df_val <- min(n_a - 1, n_b - 1)

# Calculate P-value
p_value4 <- 2 * pt(abs(t_stat4), df = df_val, lower.tail = FALSE)

cat("--- Q4: TWO MEAN TEST (T-TEST) --- \n")
cat("T-Statistic:", t_stat4, "\n")
cat("P-Value:", p_value4, "\n")
if(p_value4 < 0.05) {
  cat("Result: Reject Null Hypothesis. Weight loss differs.\n")
} else {
  cat("Result: Fail to Reject Null Hypothesis. No significant difference.\n")
}