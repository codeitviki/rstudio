# ==============================================================================
# AIM: PERFORM CHI SQUARE TEST FOR INDEPENDENT VARIABLE
# DATASET: survey (from MASS library)
# ==============================================================================

# Step 1: Import the necessary library and inspect the dataset
library(MASS) 
print(str(survey)) 
print(head(survey)) 

# ------------------------------------------------------------------------------
# 1) CHECKING RELATIONSHIP BETWEEN SMOKERS AND EXERCISES
# ------------------------------------------------------------------------------

# Define variables from the inbuilt dataset
sm = survey$Smoke 
ex = survey$Exer 

# Optional: View as a data frame to see the relationship
data = data.frame(sm, ex) 
print(head(data))

# Create a Contingency Table
ct = table(sm, ex) 
print(ct) 

# Perform Chi-Square Test
result = (chisq.test(ct)) 
print(result) 

# Decision Logic
pvalue = result$p.value 
los = 0.05 

if (pvalue > los) { 
  print("Variables are independent") 
} else { 
  print("Variables are not independent") 
}

# ------------------------------------------------------------------------------
# 2) CHECKING RELATIONSHIP BETWEEN GENDER AND SMOKERS
# ------------------------------------------------------------------------------

# Define variables
gnd = survey$Sex 
sm = survey$Smoke 

# Create table and test
ct_2 = table(gnd, sm) 
print(ct_2)
result_2 = (chisq.test(ct_2)) 
print(result_2) 

# Decision Logic
pvalue_2 = result_2$p.value 
if (pvalue_2 > los) { 
  print("Variables are independent") 
} else { 
  print("Variables are not independent") 
}

# ------------------------------------------------------------------------------
# 3) CHECKING RELATIONSHIP BETWEEN GENDER AND EXERCISES
# ------------------------------------------------------------------------------

# Define variables
gnd = survey$Sex 
ex = survey$Exer 

# Create table and test
ct_3 = table(gnd, ex) 
print(ct_3)
result_3 = (chisq.test(ct_3)) 
print(result_3) 

# Decision Logic
pvalue_3 = result_3$p.value 
if (pvalue_3 > los) { 
  print("Variables are independent") 
} else { 
  print("Variables are not independent") 
}