# ==========================================================
# 1. SINGLE POPULATION PROPORTION: ONE-TAILED TEST
# QUESTION: A company claims that 60% of its customers are 
# satisfied with its service. In a survey of 200 customers, 
# 110 reported being satisfied. At a 5% level of significance, 
# test whether the true proportion of satisfied customers 
# is LESS THAN 60%.
# ==========================================================

# Step 1: State the Hypothesis
# H0: Population Proportion >= 60%
# H1: Population Proportion < 60% (One-Tailed)

p = 0.60         # p = Claimed Population Proportion (Hypothesized value) [cite: 16]
n = 200          # n = Sample Size (Total number of customers surveyed) [cite: 17]
pcap = (110/200) # pcap = Sample Proportion (Satisfied customers / Total sample) [cite: 17]
los = 0.05       # los = Level of Significance (Alpha value) [cite: 17]

# Step 2: Calculate Z-test statistic
ztest = abs(pcap - p) / sqrt((p * (1 - p)) / n) [cite: 11]
print(paste("Z-test statistic (One-Tail Proportion):", ztest))

# Step 3: Calculate Critical Value (ONE-TAILED Syntax)
ztab = qnorm(1 - los) [cite: 11]
print(paste("Critical Value (One-Tail):", ztab))

# Step 4: Make a Decision
if (ztest < ztab) {
  print("Accept H0") [cite: 11]
} else {
  print("Reject H0") [cite: 11]
}

# ==========================================================
# 2. SINGLE POPULATION PROPORTION: TWO-TAILED TEST
# QUESTION: A biologist has produced a new variety of hybrid 
# soya plant. The botanist knows the seed germination from 
# the parent plants is 75%, but does not know the seed 
# germination from the new hybrid. He tests the claim that 
# it is DIFFERENT from the parent plants. To test this claim, 
# 450 seeds are tested and 321 germinated. Use a 5% LOS.
# ==========================================================

# Step 1: State the Hypothesis
# H0: Population Proportion = 75%
# H1: Population Proportion != 75% (Two-Tailed)

p_2 = 0.75         # p_2 = Parent plant germination rate (Claimed Proportion) [cite: 8]
n_2 = 450          # n_2 = Total seeds tested (Sample size) [cite: 10]
pcap_2 = (321/450) # pcap_2 = Hybrid germination rate (Sample Proportion) [cite: 10, 11]
los_2 = 0.05       # los_2 = 5% Level of Significance [cite: 11]

# Step 2: Calculate Z-test statistic
ztest_2tail = abs(pcap_2 - p_2) / sqrt((p_2 * (1 - p_2)) / n_2) [cite: 11]
print(paste("Z-test statistic (Two-Tail Proportion):", ztest_2tail))

# Step 3: Calculate Critical Value (TWO-TAILED Syntax)
# Dividing los by 2 for the two-tail split [cite: 11]
ztab_2tail = qnorm(1 - los_2/2) [cite: 11]
print(paste("Critical Value (Two-Tail):", ztab_2tail))

# Step 4: Make a Decision
if (ztest_2tail < ztab_2tail) {
  print("Accept H0") [cite: 11]
} else {
  print("Reject H0") [cite: 11]
}

# ==========================================================
# 3. SINGLE POPULATION MEAN: T-TEST (ONE-TAILED)
# QUESTION: Suppose the food label on a cookie bag states 
# that there is at most 2 grams of saturated fat in a single 
# cookie. In a sample of 20 cookies, it is found that the 
# mean amount of saturated fat per cookie is 2.1 gram. 
# Assume the sample SD is 0.30 gram; can we reject the 
# claim at 0.05 LOS.
# ==========================================================

# Step 1: State the Hypothesis
# H0: mu <= 2
# H1: mu > 2 (One-Tailed)

mu_t = 2          # mu_t = Claimed Population Mean [cite: 256]
xbar_t = 2.1      # xbar_t = Sample Mean observed [cite: 258]
n_t = 20          # n_t = Sample Size (n < 30, requiring t-test) [cite: 260]
sd_t = 0.3        # sd_t = Sample Standard Deviation [cite: 261]
los_t = 0.05      # los_t = Level of Significance [cite: 263]

# Step 2: Calculate T-test statistic
t_test = (abs(xbar_t - mu_t)) / (sd_t / sqrt(n_t)) [cite: 265]
print(paste("T-test statistic (One-Tail Mean):", t_test))

# Step 3: Calculate Critical Value (T-Tabulated)
# Uses degrees of freedom (df = n - 1) 
t_tab = qt(1 - los_t, n_t - 1) [cite: 267]
print(paste("T Tabulated Value:", t_tab))

# Step 4: Make a Decision
if (t_test < t_tab) {
  print("Accept HO") [cite: 272]
} else {
  print("Reject HO") [cite: 276]
}

# ==========================================================
# 4. SINGLE POPULATION MEAN: T-TEST (TWO-TAILED)
# QUESTION: A manufacturer claims the average weight of a 
# chocolate bar is 50g. A sample of 15 bars shows a mean of 
# 48g with an SD of 2g. Test if the weight is DIFFERENT 
# from the claim at 0.05 LOS.
# ==========================================================

# Step 1: State the Hypothesis
# H0: mu = 50
# H1: mu != 50 (Two-Tailed)

mu_2t = 50        # mu_2t = Claimed Population Mean (Weight)
xbar_2t = 48      # xbar_2t = Sample Mean weight
n_2t = 15         # n_2t = Small Sample size (n < 30)
sd_2t = 2         # sd_2t = Sample Standard Deviation
los_2t = 0.05     # los_2t = 5% Level of Significance

# Step 2: Calculate T-test statistic
t_test_2tail = (abs(xbar_2t - mu_2t)) / (sd_2t / sqrt(n_2t))
print(paste("T-test statistic (Two-Tail Mean):", t_test_2tail))

# Step 3: Calculate Critical Value (TWO-TAILED T-Tab)
# Divide LOS by 2 for the two-tail distribution syntax
t_tab_2tail = qt(1 - los_2t/2, n_2t - 1)
print(paste("T Tabulated Value (Two-Tail):", t_tab_2tail))

# Step 4: Make a Decision
if (t_test_2tail < t_tab_2tail) {
  print("Accept H0")
} else {
  print("Reject H0")
}