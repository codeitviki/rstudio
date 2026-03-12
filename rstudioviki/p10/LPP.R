# ==============================================================================
# NAME: PRINCE MANDAL
# PRACTICAL 11: SOLVING REAL-WORLD LPP (NUMERICAL & GRAPHICAL)
# ==============================================================================

# Load the library that contains the 'lp' function for linear programming [cite: 378, 410, 465]
library(lpSolve)

# ------------------------------------------------------------------------------
# QUESTION 1: ELECTRONICS PRODUCTION (MAXIMIZATION)
# Problem: A firm makes Laptops (x) and Tablets (y). Laptops give $150 profit, 
# Tablets give $100. Constraints: 4x + 2y <= 200 (Assembly) | 1x + 1y <= 120 (Screens).
# ------------------------------------------------------------------------------

# Define the coefficients of the objective function (150 for x, 100 for y) [cite: 383, 398, 413]
obj1 <- c(150, 100)

# Create the Left Hand Side matrix for constraints [cite: 386, 399, 415]
# byrow=TRUE means data is entered for the first equation, then the second
const.mat1 <- matrix(c(4, 2, 
                       1, 1), byrow = TRUE, nrow = 2)

# Define the inequality directions for the constraints [cite: 387, 400, 417]
const.dir1 <- c("<=", "<=")

# Define the Right Hand Side limits for Assembly hours and Screen units [cite: 388, 401, 418]
const.rhs1 <- c(200, 120)

# Run the solver for 'max' (Maximization) [cite: 389, 402, 419]
sol1 <- lp("max", obj1, const.mat1, const.dir1, const.rhs1)

# Print the optimal number of Laptops and Tablets to produce [cite: 390, 403, 420]
cat("Q1 Optimal Units (Laptops, Tablets):", sol1$solution, "\n")

# Print the maximized total profit [cite: 391, 405, 421]
cat("Q1 Max Profit:", sol1$objval, "\n\n")


# ------------------------------------------------------------------------------
# QUESTION 2: ADVERTISING REACH (MAXIMIZATION WITH GRAPH)
# Problem: Maximize audience reach Z = 50x + 80y where x is Radio ads and y is TV.
# Constraints: 2x + 4y <= 80 (Budget) | 3x + y <= 60 (Time).
# ------------------------------------------------------------------------------

# Define Objective and Constraints [cite: 438-441]
obj2 <- c(50, 80)
const.mat2 <- matrix(c(2, 4, 3, 1), byrow = TRUE, nrow = 2)
const.dir2 <- c("<=", "<=")
const.rhs2 <- c(80, 60)

# Solve numerically [cite: 442]
sol2 <- lp("max", obj2, const.mat2, const.dir2, const.rhs2)

# --- Graphical Method Plotting ---
# Create a sequence of 400 points from 0 to 100 for the x-axis [cite: 424, 449]
x_vals <- seq(0, 100, length = 400)

# Rearrange constraints to solve for y: y = (RHS - coeff1*x) / coeff2 [cite: 425-426]
y_line1 <- (80 - 2 * x_vals) / 4
y_line2 <- (60 - 3 * x_vals)

# Create the plot area for the first constraint line [cite: 428]
plot(x_vals, y_line1, type="l", lwd=2, xlab="Radio Ads", ylab="TV Ads", 
     ylim=c(0, 30), xlim=c(0, 30), main="Q2: Advertising Feasible Region")

# Add the second constraint line to the existing plot [cite: 429]
lines(x_vals, y_line2, lwd=2)

# Manually define the corner points (vertices) of the feasible region [cite: 430-431]
feasible_x2 <- c(0, 0, 16, 20)
feasible_y2 <- c(0, 20, 12, 0)

# Plot the points on the graph to show potential solutions [cite: 432]
points(feasible_x2, feasible_y2, pch = 19)

# Shade the area (Feasible Region) where all constraints overlap [cite: 433]
polygon(feasible_x2, feasible_y2, density = 24)

cat("Q2 Reach Solution:", sol2$solution, "\n")
cat("Q2 Max Reach:", sol2$objval, "\n\n")



# ------------------------------------------------------------------------------
# QUESTION 3: DIET OPTIMIZATION (MINIMIZATION)
# Problem: Minimize cost Z = 2x + 3y of two types of food. 
# Requirements: 5x + 2y >= 20 (Nutrient A) | 2x + 6y >= 18 (Nutrient B).
# ------------------------------------------------------------------------------

# Objective coefficients (Costs) [cite: 467, 492]
obj3 <- c(2, 3)

# Constraints (LHS) [cite: 470, 493]
const.mat3 <- matrix(c(5, 2, 
                       2, 6), byrow = TRUE, nrow = 2)

# Minimization direction (>=) [cite: 471, 494]
const.dir3 <- c(">=", ">=")

# Minimum required nutrients [cite: 472, 495]
const.rhs3 <- c(20, 18)

# Run solver for 'min' (Minimization) [cite: 473, 496]
sol3 <- lp("min", obj3, const.mat3, const.dir3, const.rhs3)

# Graphical Plotting for Minimization [cite: 478-483]
y_line3 <- (20 - 5 * x_vals) / 2
y_line4 <- (18 - 2 * x_vals) / 6

plot(x_vals, y_line3, type="l", lwd=2, xlab="Food X", ylab="Food Y", 
     ylim=c(0, 15), xlim=c(0, 15), main="Q3: Cost Minimization")
lines(x_vals, y_line4, lwd=2)

# Shade the unbounded feasible region above the lines [cite: 484-487]
feasible_x3 <- c(0, 3.23, 9) 
feasible_y3 <- c(10, 1.92, 0)
points(feasible_x3, feasible_y3, pch = 19)
polygon(feasible_x3, feasible_y3, density = 24)

cat("Q3 Min Cost:", sol3$objval, "\n")
cat("Q3 Quantities:", sol3$solution, "\n\n")



# ------------------------------------------------------------------------------
# QUESTION 4: LOGISTICS TRANSPORT (MINIMIZATION)
# Problem: Minimize transport cost Z = 10x + 15y between warehouses.
# Requirements: 1x + 2y >= 40 (Cargo 1) | 4x + 1y >= 60 (Cargo 2).
# ------------------------------------------------------------------------------

# Solve [cite: 521-524]
obj4 <- c(10, 15)
const.mat4 <- matrix(c(1, 2, 4, 1), byrow = TRUE, nrow = 2)
const.dir4 <- c(">=", ">=")
const.rhs4 <- c(40, 60)
sol4 <- lp("min", obj4, const.mat4, const.dir4, const.rhs4)

# Plotting logic [cite: 527-536]
y_line5 <- (40 - x_vals) / 2
y_line6 <- (60 - 4 * x_vals)

plot(x_vals, y_line5, type="l", lwd=2, xlab="Trucks X", ylab="Trucks Y", 
     ylim=c(0, 60), xlim=c(0, 60), main="Q4: Logistics Minimization")
lines(x_vals, y_line6, lwd=2)

# polygon() defines the shape of the feasible area [cite: 536]
feasible_x4 <- c(0, 11.4, 40)
feasible_y4 <- c(60, 14.3, 0)
points(feasible_x4, feasible_y4, pch = 19)
polygon(feasible_x4, feasible_y4, density = 24)

cat("Q4 Min Cost:", sol4$objval, "\n")
cat("Q4 Number of Trucks:", sol4$solution, "\n")