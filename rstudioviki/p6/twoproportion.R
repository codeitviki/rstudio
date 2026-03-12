# ==============================================================================
# 1. ONE-TAILED Z-TEST (2 PROPORTIONS)
# QUESTION: A car manufacturer is testing a new production method to see if 
# the defect rate has decreased. In the old method, 18 defects were found 
# in 200 cars. In the new method, 25 defects were found in 600 cars. 
# At a 5% level of significance, test the claim that the defect rate 
# has decreased in the new method (p1 > p2).
# ==============================================================================

# Step 1: Given Values
x1 = 18; n1 = 200    # x1 = Defects in Old Method, n1 = Sample size Group 1
x2 = 25; n2 = 600    # x2 = Defects in New Method, n2 = Sample size Group 2
los = 0.05           # los = 5% Level of Significance

# Step 2: Sample and Pooled Proportions
p1 = x1 / n1         # p1 = Sample Proportion 1 (Old)
p2 = x2 / n2         # p2 = Sample Proportion 2 (New)
p0 = (x1 + x2) / (n1 + n2) # p0 = Pooled Proportion (Combined rate)

# Step 3: Calculate Z-test statistic
z_stat = (p1 - p2) / sqrt(p0 * (1 - p0) * (1/n1 + 1/n2))

# Step 4: Calculate Critical Value (ONE-TAILED)
z_tab = qnorm(1 - los)

# Step 5: Decision
print("--- Result: 2 Proportions One-Tail (Z-Test) ---")
if (abs(z_stat) > z_tab) {
  print("Reject H0: Defect rate has significantly decreased")
} else {
  print("Accept H0: No significant decrease in defect rate")
}

# ==============================================================================
# 2. TWO-TAILED Z-TEST (2 PROPORTIONS)
# QUESTION: Researchers are testing the effectiveness of COVID-19 treatments 
# in two different groups. In Group 1, 62 out of 300 people showed recovery. 
# In Group 2, 48 out of 300 people showed recovery. At a 5% level of 
# significance, test whether the recovery proportions between the two 
# groups are different (p1 != p2).
# ==============================================================================

# Step 1: Given Values
xa = 62; na = 300    # xa = Recoveries in Group 1, na = Total in Group 1
xb = 48; nb = 300    # xb = Recoveries in Group 2, nb = Total in Group 2
los_z = 0.05

# Step 2: Sample and Pooled Proportions
pa = xa / na; pb = xb / nb
p0_z = (xa + xb) / (na + nb)

# Step 3: Calculate Z-test statistic
z_stat_2t = (pa - pb) / sqrt(p0_z * (1 - p0_z) * (1/na + 1/nb))

# Step 4: Calculate Critical Value (TWO-TAILED)
z_tab_2t = qnorm(1 - los_z / 2) # Divide LOS by 2 for two-tail

# Step 5: Decision
print("--- Result: 2 Proportions Two-Tail (Z-Test) ---")
if (abs(z_stat_2t) > z_tab_2t) {
  print("Reject H0: Recovery rates are significantly different")
} else {
  print("Accept H0: No significant difference found")
}



# ==============================================================================
# 3. ONE-TAILED T-TEST (2 PROPORTIONS)
# QUESTION: A car manufacturer tests if a defect rate has decreased. 
# Old: 18/200, New: 25/600. Test at 5% LOS if the defect rate has 
# decreased (p1 > p2) using a T-distribution with df = 798.
# ==============================================================================

# Step 1: Given Values
df_p = 798           # df = n1 + n2 - 2

# Step 2: Calculate T-test statistic (Same formula as Z-test)
t_stat_p = (p1 - p2) / sqrt(p0 * (1 - p0) * (1/n1 + 1/n2))

# Step 3: Calculate Critical Value (ONE-TAILED)
t_tab_p = abs(qt(los, df_p))

# Step 4: Decision
print("--- Result: 2 Proportions One-Tail (T-Test) ---")
if (abs(t_stat_p) > t_tab_p) {
  print("Reject H0")
} else {
  print("Accept H0")
}

# ==============================================================================
# 4. TWO-TAILED T-TEST (2 PROPORTIONS)
# QUESTION: Researchers test COVID-19 recovery. Group 1: 62/300 recovered. 
# Group 2: 48/300 recovered. Test at 5% LOS if the recovery proportions 
# are DIFFERENT using T-distribution with df = 598.
# ==============================================================================

# Step 1: Given Values
df_2p = 598          # df = na + nb - 2

# Step 2: Calculate T-test statistic
t_stat_2p = (pa - pb) / sqrt(p0_z * (1 - p0_z) * (1/na + 1/nb))

# Step 3: Calculate Critical Value (TWO-TAILED)
t_tab_2p = abs(qt(los_z / 2, df_2p))

# Step 4: Decision
print("--- Result: 2 Proportions Two-Tail (T-Test) ---")
if (abs(t_stat_2p) > t_tab_2p) {
  print("Reject H0")
} else {
  print("Accept H0")
}