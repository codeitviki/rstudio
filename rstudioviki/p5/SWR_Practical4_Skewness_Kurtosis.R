# --- Step 1: Create and Load Data ---
# Dataset defined in Practical 4
marks_data <- "marks
45
21
47
49
17
33
41
43
23
41
32
12
9
21
50
12
7
17
48"

write(marks_data, file = "marks.csv")

# Load required library
library("moments") # 

# Set directory and read the data
setwd("c://users//user-1//krish_sy") # 
data = read.csv("marks.csv") # 
d = data$marks # 

# --- Step 2: Calculate Skewness and Kurtosis ---
# Calculate the 3rd and 4th moments
sk = skewness(d) # 
kt = kurtosis(d) # 

print(paste("Skewness:", sk))
print(paste("Kurtosis:", kt))

# --- Step 3: Statistical Interpretation ---
# Logic to determine the type of Skewness 
if(sk < 0) {
  print("Negatively skewed")
} else if(sk > 0) {
  print("Positively skewed")
} else {
  print("Symmetric")
}

# Logic to determine the type of Kurtosis 
if(kt < 3) {
  print("Platykurtic")
} else if(kt > 3) {
  print("Leptokurtic")
} else {
  print("Mesokurtic")
}

# --- Step 4: Data Visualization ---
# Define Mean for the green center line
mu = mean(d)

# Draw the histogram with a probability density scale
hist(d, 
     probability = TRUE,     # Required for density overlay 
     col = "hotpink",        # Set bar color 
     xlab = "Marks",         # 
     ylab = "Density",       # 
     main = "Histogram of d") # 

# Add the smooth red density curve 
lines(density(d), col = "red", lwd = 2)

# Add a green center line at the Mean 
abline(v = mu, col = "green", lwd = 2)




# --- Step 1: Create and Import the CSV File --- using many data 
# Creating a demo salary CSV string
csv_content <- "id,ename,sal,exp
1,Emp1,25000,5
2,Emp2,28000,4
3,Emp3,50000,3
4,Emp4,100000,1
5,Emp5,60000,5
6,Emp6,150000,8
7,Emp7,75000,5
8,Emp8,200000,10
9,Emp9,80000,2
10,Emp10,60000,2"

# Write the data to a file named 'salary.csv' 
write(csv_content, file = "salary.csv")

# Set working directory and read the file 
# setwd("c://users//user-1//krish_sy") 
data = read.csv("salary.csv")
d = data$sal  # Using the salary column

# Load the moments library as per practical syntax 
library("moments")

# --- Step 2: Calculate Skewness and Kurtosis ---
sk = skewness(d)
print("skewness")
print(sk)

kt = kurtosis(d)
print("Kurtosis")
print(kt)

# --- Step 3: Statistical Interpretation (PDF Syntax) ---
# Skewness Logic 
if(sk < 0) {
  print("Negatively skewed")
} else if(sk > 0) {
  print("Positively skewed")
} else {
  print("Symmetric")
}

# Kurtosis Logic 
if(kt < 3) {
  print("Platykurtic")
} else if(kt > 3) {
  print("Leptokurtic")
} else {
  print("Mesokurtic")
}

# --- Step 4: Data Visualization (PDF Syntax) ---
# Defining Mean for markers 
mu = mean(d)

# Histogram with density scaling and hotpink color 
hist(d, 
     probability = TRUE, 
     col = "hotpink", 
     xlab = "Salary", 
     ylab = "Density", 
     main = "Histogram of Salary Data")

# Add the smooth red density curve 
lines(density(d), col = "red", lwd = 2)

# Add Mean and Standard Deviation lines 
sd_val = sd(d)
abline(v = mu, col = "green", lwd = 2)
abline(v = c(mu - sd_val, mu + sd_val), col = "red", lwd = 2)