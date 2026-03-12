# ==========================================================
# Q1) Suppose the manufacturer claim that the mean life time 
# of a light bulb is greater than equal to 10,000 hours in 
# a sample of 50 light bulb. It was found that they only 
# last 9,900 hours on average. Assume the population SD 
# is 120 hours. Can we reject the claim by the 
# manufacturer at 5% LOS.
# ==========================================================

# Step 1: state the hypothesis
HO = "Life time of light bulb is greater than equal to 10,000"
H1 = "Life time of light bulb is less than 10,000"

# Step 2: Test Statistics
mu = 10000
xbar = 9900
n = 50
sd = 120
los = 0.05

# Calculation
ztest = (abs(xbar - mu)) / (sd / sqrt(n))

# z tabulated value
ztab = qnorm(1 - los)

# make a decision
print("--- Result for Q1 (Z-test) ---")
if (ztest < ztab) {
  print("Accept HO")
  print(HO)
} else {
  print("Reject HO")
  print(H1)
}

# ==========================================================
# Q2) Suppose the food label on a cookie bag states that 
# there is at most 2 grams of saturated fat in a single 
# cookie. In a sample of 20 cookies, it is found that the 
# mean amount of saturated fat per cookie is 2.1 gram. 
# Assume the sample SD is 0.30 gram; can we reject the 
# claim at 0.05 LOS.
# ==========================================================

# step 1: state the hypothesis
HO_t = "mu<=2"
H1_t = "mu>2"

# Step 2: Test Statistics
mu_t = 2
xbar_t = 2.1
n_t = 20
sd_t = 0.3
los_t = 0.05

# Calculation
t_test = (abs(xbar_t - mu_t)) / (sd_t / sqrt(n_t))

# t tabulated value
t_tab = qt(1 - los_t, n_t - 1)

# make a decision
print("--- Result for Q2 (T-test) ---")
cat("t test statistic value:", t_test, "\n")
cat("t tabulated value:", t_tab, "\n")

if (t_test < t_tab) {
  print("Accept HO")
  print(HO_t)
} else {
  print("Reject HO")
  print(H1_t)
}