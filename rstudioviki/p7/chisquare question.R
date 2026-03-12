

# ------------------------------------------------------------------------------
# 1. CHI-SQUARE TEST OF INDEPENDENCE
# ------------------------------------------------------------------------------

# QUESTION 1:
# A survey investigates whether exercise habits affect obesity.
# Data: Regular (20 Obese, 40 Not Obese) | Rarely (35 Obese, 25 Not Obese)
# Test whether exercise habits and obesity are independent at the 5% level.
# ------------------------------------------------------------------------------
obs1 <- matrix(c(20, 40, 35, 25), nrow = 2, byrow = TRUE)
test1 <- chisq.test(obs1, correct = FALSE)

cat("--- QUESTION 1: EXERCISE VS OBESITY --- \n")
print(test1)
if(test1$p.value < 0.05) {
  cat("RESULT: H1 - Exercise habits and obesity are DEPENDENT (related).\n\n")
} else {
  cat("RESULT: H0 - Exercise habits and obesity are INDEPENDENT.\n\n")
}

# QUESTION 2:
# A study examines whether gender influences preference for online shopping.
# Data: Male (55 Prefer Online, 45 Prefer Store) | Female (65 Prefer Online, 35 Prefer Store)
# Test whether shopping preference is independent of gender.
# ------------------------------------------------------------------------------
obs2 <- matrix(c(55, 45, 65, 35), nrow = 2, byrow = TRUE)
test2 <- chisq.test(obs2, correct = FALSE)

cat("--- QUESTION 2: GENDER VS SHOPPING --- \n")
print(test2)
if(test2$p.value < 0.05) {
  cat("RESULT: H1 - Shopping preference is DEPENDENT on gender.\n\n")
} else {
  cat("RESULT: H0 - Shopping preference is INDEPENDENT of gender.\n\n")
}

# QUESTION 3:
# A college studies whether type of study method affects exam results.
# Data: Group Study (48 Pass, 12 Fail) | Self Study (40 Pass, 20 Fail)
# Test whether study method and exam performance are independent.
# ------------------------------------------------------------------------------
obs3 <- matrix(c(48, 12, 40, 20), nrow = 2, byrow = TRUE)
test3 <- chisq.test(obs3, correct = FALSE)

cat("--- QUESTION 3: STUDY METHOD VS EXAM --- \n")
print(test3)
if(test3$p.value < 0.05) {
  cat("RESULT: H1 - Study method and exam performance are DEPENDENT.\n\n")
} else {
  cat("RESULT: H0 - Study method and exam performance are INDEPENDENT.\n\n")
}


# ------------------------------------------------------------------------------
# 2. CHI-SQUARE GOODNESS OF FIT
# ------------------------------------------------------------------------------

# QUESTION 4:
# A die is rolled 60 times with the following results:
# Face: 1, 2, 3, 4, 5, 6 | Observed: 8, 11, 9, 12, 10, 10
# Test whether the die is fair.
# ------------------------------------------------------------------------------
obs4 <- c(8, 11, 9, 12, 10, 10)
prob4 <- rep(1/6, 6) # Fair die expectation
test4 <- chisq.test(obs4, p = prob4)

cat("--- QUESTION 4: FAIR DIE TEST --- \n")
print(test4)
if(test4$p.value < 0.05) {
  cat("RESULT: H1 - The die is NOT FAIR.\n\n")
} else {
  cat("RESULT: H0 - The die is FAIR.\n\n")
}

# QUESTION 5:
# A teacher expects grades (A, B, C, D) to follow probabilities (0.25, 0.35, 0.25, 0.15).
# In a class of 100 students, the grades observed are: A=30, B=28, C=27, D=15.
# Test whether the observed grades follow the expected distribution.
# ------------------------------------------------------------------------------
obs5 <- c(30, 28, 27, 15)
prob5 <- c(0.25, 0.35, 0.25, 0.15)
test5 <- chisq.test(obs5, p = prob5)

cat("--- QUESTION 5: GRADE DISTRIBUTION --- \n")
print(test5)
if(test5$p.value < 0.05) {
  cat("RESULT: H1 - Observed grades DO NOT follow the expected distribution.\n\n")
} else {
  cat("RESULT: H0 - Observed grades FOLLOW the expected distribution.\n\n")
}

# QUESTION 6:
# A spinner has 4 equal sections labeled A, B, C, and D.
# It is spun 80 times with the results: A=18, B=22, C=20, D=20.
# Test whether the spinner is fair.
# ------------------------------------------------------------------------------
obs6 <- c(18, 22, 20, 20)
prob6 <- rep(1/4, 4) # 4 equal sections
test6 <- chisq.test(obs6, p = prob6)

cat("--- QUESTION 6: SPINNER FAIRNESS --- \n")
print(test6)
if(test6$p.value < 0.05) {
  cat("RESULT: H1 - The spinner is NOT FAIR.\n\n")
} else {
  cat("RESULT: H0 - The spinner is FAIR.\n\n")
}