# ==============================================================================
# 1. ONE-TAILED Z-TEST (2 MEANS)
# QUESTION: A biologist is studying the effect of stem surgery on plant growth. 
# Compare the surgery results between two groups where the sample mean of 
# Group 1 is 2.26 and Group 2 is 3.23. The sample sizes are 98 and 93 
# respectively. The population standard deviation is known to be 1.78. 
# At a 5% level of significance, test the claim that the mean of the 
# first population is less than the second population (mu1 < mu2).
# ==============================================================================

# Step 1: Given Values
n1 = 98           # n1 = Sample size of Group 1
n2 = 93           # n2 = Sample size of Group 2
xbar1 = 2.26      # xbar1 = Observed Sample Mean of Group 1
xbar2 = 3.23      # xbar2 = Observed Sample Mean of Group 2
sigma = 1.78      # sigma = Known Population Standard Deviation
los = 0.05        # los = Level of Significance (Alpha)

# Step 2: Calculate Z-test statistic
z_stat = abs(xbar1 - xbar2) / sqrt((sigma^2 / n1) + (sigma^2 / n2))

# Step 3: Calculate Critical Value (ONE-TAILED)
z_tab = qnorm(1 - los) 

# Step 4: Decision
print("--- Result: 2 Means One-Tail (Z-Test) ---")
if (z_stat < z_tab) {
  print("Accept H0: No significant difference")
} else {
  print("Reject H0: Mean 1 is significantly less than Mean 2")
}

# ==============================================================================
# 2. ONE-TAILED T-TEST (2 MEANS)
# QUESTION: A biologist is studying the effect of stem surgery on plant growth. 
# Compare the surgery results where xbar1 = 2.26 and xbar2 = 3.23. The sample 
# sizes are 98 and 93. Assume the population standard deviation is unknown 
# and the sample standard deviation is 1.78. Test at 5% LOS (df=92) 
# if the first population mean is less than the second (mu1 < mu2).
# ==============================================================================

# Step 1: Given Values
df = 92           # df = Degrees of Freedom (Provided)
s1 = 1.78         # s1 = Sample Standard Deviation 1
s2 = 1.78         # s2 = Sample Standard Deviation 2

# Step 2: Calculate T-test statistic
t_stat = abs(xbar1 - xbar2) / sqrt((s1^2 + s2^2) / (n1 + n2))

# Step 3: Calculate Critical Value (ONE-TAILED)
t_tab = abs(qt(los, df)) 

# Step 4: Decision
print("--- Result: 2 Means One-Tail (T-Test) ---")
if (t_stat < t_tab) {
  print("Accept H0")
} else {
  print("Reject H0")
}



# ==============================================================================
# 3. TWO-TAILED Z-TEST (2 MEANS)
# QUESTION: A study was conducted to compare the home run records of two 
# different baseball seasons. Group 1 (n=70) has a mean distance of 418.5. 
# Group 2 (n=66) has a mean of 404.8. Assume a known population standard 
# deviation of 40. At a 5% level of significance, test the claim that 
# there is a significant difference between the two seasons (mu1 != mu2).
# ==============================================================================

# Step 1: Given Values
n1_z = 70; n2_z = 66
xbar1_z = 418.5; xbar2_z = 404.8
sigma_z = 40      # Known Population Standard Deviation
los_z = 0.05

# Step 2: Calculate Z-test statistic
z_stat_2t = abs(xbar1_z - xbar2_z) / sqrt((sigma_z^2 / n1_z) + (sigma_z^2 / n2_z))

# Step 3: Calculate Critical Value (TWO-TAILED)
z_tab_2t = qnorm(1 - los_z / 2) 

# Step 4: Decision
print("--- Result: 2 Means Two-Tail (Z-Test) ---")
if (z_stat_2t < z_tab_2t) {
  print("Accept H0: No significant difference")
} else {
  print("Reject H0: Significant difference exists")
}

# ==============================================================================
# 4. TWO-TAILED T-TEST (2 MEANS)
# QUESTION: A study was conducted to compare the home run records of two 
# different baseball seasons. Group 1 (n=70) has a mean of 418.5 and 
# SD of 45.5. Group 2 (n=66) has a mean of 404.8 and SD of 35.7. 
# At a 5% level of significance, test the claim that there is a 
# significant difference between the distances (mu1 != mu2) with df = 65.
# ==============================================================================

# Step 1: Given Values
df_m = 65
sd1_m = 45.5; sd2_m = 35.7

# Step 2: Calculate T-test statistic
t_stat_2t = abs((xbar1_z - xbar2_z) / sqrt((sd1_m^2 + sd2_m^2) / (n1_z + n2_z)))

# Step 3: Calculate Critical Value (TWO-TAILED)
t_tab_2t = abs(qt(los_z / 2, df_m))

# Step 4: Decision
print("--- Result: 2 Means Two-Tail (T-Test) ---")
if (t_stat_2t < t_tab_2t) {
  print("Accept H0")
} else {
  print("Reject H0")
}