# --- Step 1: Data Setup ---
# Creating the demo CSV string [cite: 89]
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

# Write to file and read it back [cite: 5]
write(csv_content, file = "data_stats.csv")
df <- read.csv("data_stats.csv")
val <- df$sal

# --- Step 2: Statistical Calculations ---
# Percentiles (divide data into 100 equal parts)
percentiles_val <- quantile(val, probs = c(0.25, 0.50, 0.75))

# Deciles (divide data into 10 equal parts)
deciles_val <- quantile(val, probs = seq(0, 1, by = 0.1))

# Moments (requires e1071 library)
# install.packages("e1071")
library(e1071)
skew_val <- skewness(val)  # 3rd Moment
kurt_val <- kurtosis(val)  # 4th Moment

# Print results to console
print("--- Statistical Results ---")
print("Percentiles (25th, 50th, 75th):")
print(percentiles_val)
print("Deciles:")
print(deciles_val)
print(paste("Skewness:", skew_val))
print(paste("Kurtosis:", kurt_val))

# --- Step 3: Data Visualization ---
# Histogram with Density Line matching the reference image style
hist(val, 
     breaks = 5, 
     col = "hotpink",            # Matches pink bars [cite: 15]
     main = "Histogram of Salary Data", 
     xlab = "Salary",            # [cite: 16]
     ylab = "Density",           # [cite: 16]
     prob = TRUE)                # Required for density overlay

# Add the smooth red density line
lines(density(val), 
      col = "red", 
      lwd = 2)

# Add vertical markers (Quartiles)
# Red lines for 25th and 75th percentiles, Green for Median (50th)
abline(v = quantile(val, 0.25), col = "red", lwd = 2)
abline(v = median(val), col = "green", lwd = 2)
abline(v = quantile(val, 0.75), col = "red", lwd = 2)

# Add legend for clarity
legend("topright", 
       legend = c("Density Curve", "Median", "Quartiles"), 
       col = c("red", "green", "red"), 
       lwd = 2, lty = c(1, 1, 1))