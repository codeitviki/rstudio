#independence of variable ================================================================
# 1) MOVIE TYPE AND SNACK PREFERENCE (Manual Entry)
# QUESTION: A cinema manager wants to know if the type of movie (Action, Horror, 
# Comedy, Family) affects whether a customer buys snacks. 
# Data: Action(50 Yes, 75 No), Horror(125 Yes, 175 No), Comedy(90 Yes, 30 No), 
# Family(45 Yes, 10 No). Test at 5% LOS.
# ==============================================================================
ho = "variables are independent" [cite: 328]
h1 = "variables are not independent" [cite: 329]

# Create Matrix: 4 rows (Movies) and 2 columns (Snacks)
data1 = matrix(c(50, 75, 125, 175, 90, 30, 45, 10), 
               nrow = 4, byrow = TRUE) [cite: 330, 331]

# Assign Names to Rows and Columns
dimnames(data1) = list(movie = c("action", "horror", "comedy", "family"), 
                       snacks = c("yes", "no")) [cite: 332, 334, 336]

# Perform Test
res1 = chisq.test(data1) [cite: 337]
print(res1) [cite: 338]



# GOODNESS OF FIT 
# ==============================================================================
# 1) DICE FAIRNESS CHECK (Manual Entry)
# QUESTION: A die is rolled 60 times. Observed frequencies for faces 1-6 are 
# 8, 12, 10, 11, 9, 10. Test if the die is fair (Equal 1/6 probability).
# ==============================================================================
ho_fit = "data follows given dist" [cite: 420]
h1_fit = "data does not follow given dist" [cite: 421]

ob1 = c(8, 12, 10, 11, 9, 10) [cite: 422, 434]
ex_prb1 = c(1/6, 1/6, 1/6, 1/6, 1/6, 1/6) [cite: 423, 435]

res_f1 = chisq.test(ob1, p = ex_prb1) [cite: 424, 436]
pv_f1 = res_f1$p.value [cite: 426, 437]

if (pv_f1 > 0.05) {
  print(ho_fit) [cite: 427, 428, 438, 440]
} else {
  print(h1_f1) [cite: 429, 431, 441, 444]
}

# ==============================================================================
# 2) IRIS SPECIES UNIFORMITY (Inbuilt 'iris' Data)
# QUESTION: Test if the three Iris species (Setosa, Versicolor, Virginica) 
# occur with equal frequency (uniform distribution) in the 'iris' dataset.
# ==============================================================================
data_iris = iris [cite: 482]
ob_iris = as.numeric(table(data_iris$Species)) [cite: 485, 486, 501, 502]

# Set equal probability for each of the 3 species
ex_prb_iris = rep(1/length(ob_iris), length(ob_iris)) [cite: 487, 503]

res_iris = chisq.test(ob_iris, p = ex_prb_iris) [cite: 489, 504]
pv_iris = res_iris$p.value [cite: 491, 505]

if (pv_iris > 0.05) {
  print("data follows given dist") [cite: 492, 493, 506, 508]
} else {
  print("data does not follow given dist") [cite: 494, 497, 509, 512]
}

# ==============================================================================
# 3) BLOOD TYPE DISTRIBUTION (Manual Entry)
# QUESTION: In a population, blood types A, B, AB, and O are expected at 
# 30%, 20%, 10%, and 40%. A sample of 100 shows: 25, 25, 15, 35. Test the fit.
# ==============================================================================
ob3 = c(25, 25, 15, 35)
ex_prb3 = c(0.30, 0.20, 0.10, 0.40)

res_f3 = chisq.test(ob3, p = ex_prb3)
if (res_f3$p.value > 0.05) {
  print("Matches Expected Population")
} else {
  print("Does Not Match Expected Population")
}

# ==============================================================================
# 4) GRADE PROBABILITY DISTRIBUTION (Manual Entry)
# QUESTION: Test if a set of student grades follows a theoretical 
# distribution with probabilities: 0.2, 0.25, 0.25, 0.1, and 0.2.
# ==============================================================================
ob4 = c(20, 25, 25, 10, 20) 
ex_prb4 = c(0.2, 0.25, 0.25, 0.1, 0.2) [cite: 456, 469]

res_f4 = chisq.test(ob4, p = ex_prb4) [cite: 457, 470]

if (res_f4$p.value > 0.05) {
  print("data follows given dist") [cite: 459, 460, 472, 474]
} else {
  print("data does not follow given dist") [cite: 461, 462, 475, 478]
}

# ==============================================================================
# 5) CUSTOMER ARRIVALS (Manual Entry)
# QUESTION: A shop expects equal customers Monday to Friday. 
# Actual counts are: 50, 60, 45, 55, 70. Test if arrivals are uniform.
# ==============================================================================
ob5 = c(50, 60, 45, 55, 70)
ex_prb5 = rep(1/5, 5)

res_f5 = chisq.test(ob5, p = ex_prb5)
if (res_f5$p.value > 0.05) {
  print("Uniform Distribution")
} else {
  print("Not Uniform Distribution")
}

# Decision Logic
pv1 = res1$p.value [cite: 340]
los = 0.05 [cite: 341]

if (pv1 > los) {
  print(ho) [cite: 342, 343]
} else {
  print(h1) [cite: 344, 346]
}

# ==============================================================================
# 2) STUDENT SMOKING AND EXERCISE (Inbuilt 'survey' Data)
# QUESTION: Using the 'survey' dataset, investigate if a student's smoking 
# habits are independent of their exercise frequency at a 5% LOS.
# ==============================================================================
library(MASS) [cite: 171]
sm = survey$Smoke [cite: 174, 175]
ex = survey$Exer [cite: 176, 177]

ct2 = table(sm, ex) [cite: 181]
res2 = chisq.test(ct2) [cite: 183]
pv2 = res2$p.value [cite: 187]

if (pv2 > 0.05) {
  print("Variables are independent") [cite: 189, 190]
} else {
  print("Variables are not independent") [cite: 191, 192]
}

# ==============================================================================
# 3) GENDER AND SMOKING HABITS (Inbuilt 'survey' Data)
# QUESTION: Perform a Chi-Square test to determine if there is a significant 
# association between a student's gender (Sex) and their smoking habits (Smoke).
# ==============================================================================
gnd = survey$Sex [cite: 230, 231]
sm_3 = survey$Smoke [cite: 232]

ct3 = table(gnd, sm_3) [cite: 233]
res3 = chisq.test(ct3) [cite: 236]
pv3 = res3$p.value [cite: 238]

if (pv3 > 0.05) {
  print("Variables are independent") [cite: 241, 243]
} else {
  print("Variables are not independent") [cite: 244, 248]
}

# ==============================================================================
# 4) GENDER AND EXERCISE FREQUENCY (Inbuilt 'survey' Data)
# QUESTION: Test the independence between gender and exercise frequency 
# using the 'survey' dataset at a 5% level of significance.
# ==============================================================================
ex_4 = survey$Exer [cite: 286, 288]
gnd_4 = survey$Sex [cite: 285, 287]

ct4 = table(gnd_4, ex_4) [cite: 289]
res4 = chisq.test(ct4) [cite: 292]

if (res4$p.value > 0.05) {
  print("variables are independent") [cite: 298, 300]
} else {
  print("variables are not independent") [cite: 301, 303]
}

# ==============================================================================
# 5) PRODUCT DEFECTS BY SHIFT (Manual Entry)
# QUESTION: A factory manager wants to know if the number of defective items 
# is related to the work shift. Data: Morning(5 Defect, 95 OK), 
# Evening(12 Defect, 88 OK), Night(18 Defect, 82 OK).
# ==============================================================================
data5 = matrix(c(5, 95, 12, 88, 18, 82), nrow = 3, byrow = TRUE)
res5 = chisq.test(data5)

if (res5$p.value > 0.05) {
  print("Shift and Quality are independent")
} else {
  print("Shift and Quality are not independent")
}