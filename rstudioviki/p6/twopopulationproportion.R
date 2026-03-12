# ==========================================================
# A) TEST OF 2 POPULATION MEANS (T-TEST)
# ==========================================================

# --- 1. TWO POPULATION MEANS: ONE-TAILED TEST ---
# QUESTION: A biologist is studying the effect of stem surgery 
# on plant growth. Compare the surgery results between two 
# groups where the sample mean of Group 1 is 2.26 and Group 2 
# is 3.23. At a 5% LOS, test the claim that the mean of the 
# first population is less than the second (mu1 < mu2).

# Step 1: Given Values
n1 = 98           # n1 = Sample size of Group 1 [cite: 24]
n2 = 93           # n2 = Sample size of Group 2 [cite: 24]
xbar1 = 2.26      # xbar1 = Sample Mean of Group 1 [cite: 24]
xbar2 = 3.23      # xbar2 = Sample Mean of Group 2 [cite: 24]
sd1 = 1.78        # sd1 = Standard Deviation of Group 1 [cite: 24]
sd2 = 1.78        # sd2 = Standard Deviation of Group 2 [cite: 24]
los = 0.05        # los = 5% Level of Significance [cite: 24]
df = 92           # df = Degrees of Freedom [cite: 24]

# Step 2: Calculate T-test statistic
ttest = abs(xbar1 - xbar2) / sqrt((sd1**2 + sd2**2) / (n1 + n2)) # [cite: 24]

# Step 3: Calculate Critical Value (ONE-TAILED)
ttab = abs(qt(los, df)) # [cite: 24]

# Step 4: Decision
print("--- Result: 2 Means One-Tail ---")
if (ttest < ttab) { print("Accept H0") } else { print("Reject H0") } # [cite: 24]


# --- 2. TWO POPULATION MEANS: TWO-TAILED TEST ---
# QUESTION: A study was conducted to compare the home run 
# records of two baseball seasons. Group 1 (n=70) has a mean 
# of 418.5 and SD of 45.5. Group 2 (n=66) has a mean of 404.8 
# and SD of 35.7. At a 5% LOS, test if there is a significant 
# DIFFERENCE between the two seasons (mu1 != mu2).

# Step 1: Given Values
n1_2 = 70; n2_2 = 66      # Sample sizes [cite: 25]
xbar1_2 = 418.5           # Mean of Group 1 [cite: 25]
xbar2_2 = 404.8           # Mean of Group 2 [cite: 25]
sd1_2 = 45.5; sd2_2 = 35.7 # Standard Deviations [cite: 25]
los_2 = 0.05              # Level of Significance [cite: 25]
df_2 = 65                 # Degrees of Freedom [cite: 25]

# Step 2: Calculate T-test statistic
ttest_2 = abs((xbar1_2 - xbar2_2) / sqrt((sd1_2**2 + sd2_2**2) / (n1_2 + n2_2))) # [cite: 25]

# Step 3: Calculate Critical Value (TWO-TAILED)
ttab_2 = abs(qt(los_2 / 2, df_2)) # [cite: 25]

# Step 4: Decision
print("--- Result: 2 Means Two-Tail ---")
if (ttest_2 < ttab_2) { print("Accept H0") } else { print("Reject H0") } # [cite: 25]


# ==========================================================
# B) TEST OF 2 POPULATION PROPORTIONS (Z-TEST)
# ==========================================================

# --- 1. TWO POPULATION PROPORTIONS: ONE-TAILED TEST ---
# QUESTION: A car manufacturer tests if a defect rate has 
# decreased. In the old method, 18 defects were found in 200 
# cars. In the new method, 25 defects were found in 600 cars. 
# At a 5% LOS, test if the defect rate has decreased (p1 > p2).

# Step 1: Given values
x1_p = 18; n1_p = 200     # x1 = Defects, n1 = Sample size [cite: 27]
x2_p = 25; n2_p = 600     # x2 = Defects, n2 = Sample size [cite: 27]
los_p = 0.05              # Level of Significance [cite: 27]

# Step 2: Sample and Pooled Proportions
p1_p = x1_p / n1_p        # Sample Proportion 1 [cite: 27]
p2_p = x2_p / n2_p        # Sample Proportion 2 [cite: 27]
p0_p = (x1_p + x2_p) / (n1_p + n2_p) # p0 = Pooled Proportion [cite: 27]

# Step 3: Calculate Z-test statistic
ztest_p = (p1_p - p2_p) / sqrt(p0_p * (1 - p0_p) * (1/n1_p + 1/n2_p)) # [cite: 27]

# Step 4: Calculate Critical Value (ONE-TAILED)
ztab_p = qnorm(1 - los_p) # [cite: 27]

# Step 5: Decision
print("--- Result: 2 Proportions One-Tail ---")
if (abs(ztest_p) > ztab_p) { print("Reject H0") } else { print("Accept H0") } # [cite: 27]


# --- 2. TWO POPULATION PROPORTIONS: TWO-TAILED TEST ---
# QUESTION: Researchers test COVID-19 recovery rates. 
# Group 1: 62 out of 300 recovered. Group 2: 48 out of 300 
# recovered. Test at 5% LOS if the recovery proportions are 
# DIFFERENT between the groups (p1 != p2).

# Step 1: Given values
x1_2p = 62; n1_2p = 300   # Recoveries and Sample Size [cite: 28]
x2_2p = 48; n2_2p = 300   # Recoveries and Sample Size [cite: 28]
los_2p = 0.05             # Level of Significance [cite: 28]

# Step 2: Sample and Pooled Proportions
p1_2p = x1_2p / n1_2p     # Sample Proportion 1 [cite: 28]
p2_2p = x2_2p / n2_2p     # Sample Proportion 2 [cite: 28]
p0_2p = (x1_2p + x2_2p) / (n1_2p + n2_2p) # Pooled Proportion [cite: 28]

# Step 3: Calculate Z-test statistic
ztest_2p = (p1_2p - p2_2p) / sqrt(p0_2p * (1 - p0_2p) * (1/n1_2p + 1/n2_2p)) # [cite: 28]

# Step 4: Calculate Critical Value (TWO-TAILED)
ztab_2p = qnorm(1 - los_2p / 2) # [cite: 28]

# Step 5: Decision
print("--- Result: 2 Proportions Two-Tail ---")
if (abs(ztest_2p) > ztab_2p) { print("Reject H0") } else { print("Accept H0") } # [cite: 28]