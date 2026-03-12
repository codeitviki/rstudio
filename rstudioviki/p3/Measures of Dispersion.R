# --- Step 1: Define the Dataset ---
# Revenue data for 12 months
r = c(1000, 5670, 7890, 6456, 3455, 1500, 6000, 5000, 7800, 9000, 8900, 1200) [cite: 51]

# --- Step 2: Calculate Central Tendency ---
# Arithmetic Mean
mean_val = mean(r)
print(paste("Mean:", mean_val))

# Median (Middle value)
median_val = median(r)
print(paste("Median:", median_val))

# Custom function for Mode (Most frequent value)
get_mode = function(x) {
  unique_vals = unique(x)
  unique_vals[which.max(tabulate(match(x, unique_vals)))]
}
mode_val = get_mode(r)
print(paste("Mode:", mode_val))

# --- Step 3: Execute Measures of Dispersion ---
# Standard Deviation (Average distance from the mean)
std_dev = sd(r)
print(paste("Standard Deviation:", std_dev))

# Variance (Squared deviation)
variance_val = var(r)
print(paste("Variance:", variance_val))

# Range (Difference between Max and Min)
revenue_range = range(r)
range_value = diff(revenue_range)
print(paste("Range:", range_value))

# --- Step 4: Analyze Quartiles & IQR ---
# Quartiles (Dividing data into 25%, 50%, 75% sections)
quartiles = quantile(r)
print("Quartiles:")
print(quartiles)

# Interquartile Range (Range of the middle 50% of data)
iqr_val = IQR(r)
print(paste("Interquartile Range (IQR):", iqr_val))

# --- Step 5: Visualization (Optional check) ---
# Boxplot visually represents Quartiles, Median, and Range
boxplot(r, main="Revenue Dispersion Analysis", horizontal=TRUE, col="lightblue")



# --- SWR Practical: Measures of Dispersion --- for a  csv file


# Step 1: Create a demo CSV file
demo_data <- "id,ename,sal,exp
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

write(demo_data, file = "demo_stats.csv")

# Step 2: Read the CSV data
df <- read.csv("demo_stats.csv")
sal_data <- df$sal

# Step 3: Central Tendency
mean_val <- mean(sal_data)
median_val <- median(sal_data)

# Custom function for Mode
get_mode <- function(x) {
  unique_vals <- unique(x)
  unique_vals[which.max(tabulate(match(x, unique_vals)))]
}
mode_val <- get_mode(sal_data)

# Step 4: Measures of Dispersion
std_dev <- sd(sal_data)           # Standard Deviation
variance_val <- var(sal_data)      # Variance
range_vals <- range(sal_data)      # Returns Min and Max
total_range <- diff(range_vals)    # Range (Max - Min)

# Step 5: Quartiles and IQR
quartiles <- quantile(sal_data)    # 0, 25, 50, 75, 100 percentiles
iqr_val <- IQR(sal_data)           # Interquartile Range

# Step 6: Print Results
print(paste("Mean:", mean_val))
print(paste("Median:", median_val))
print(paste("Mode:", mode_val))
print(paste("Standard Deviation:", std_dev))
print(paste("Variance:", variance_val))
print(paste("Full Range:", total_range))
print("Quartiles:")
print(quartiles)
print(paste("Interquartile Range (IQR):", iqr_val))

# Optional Visualization
boxplot(sal_data, main="Salary Dispersion Analysis", horizontal=TRUE, col="lightgreen")