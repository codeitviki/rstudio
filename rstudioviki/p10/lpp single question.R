# ==============================================================================
# NAME: PRINCE MANDAL
# CLASS: SYIT
# SUBJECT: SR
# PRACTICAL 11: LPP MAXIMIZATION AND MINIMIZATION (MANUFACTURING FIRM)
# ==============================================================================

library(lpSolve) # Load the linear programming library 

# ------------------------------------------------------------------------------
# FULL QUESTION:
# A manufacturing firm produces two products, x and y. The profit (or cost) 
# from product x is 6 units and from product y is 4 units. 
# The production is subject to two machine hour constraints: 
# 1. 2x + 2y [Direction] 120 
# 2. 3x + y [Direction] 60
# Find the units of x and y that optimize the total value Z = 6x + 4y.
# ------------------------------------------------------------------------------

# ------------------------------------------------------------------------------
# PART 1: MAXIMIZATION LOGIC (Maximize Profit Z = 6x + 4y)
# ------------------------------------------------------------------------------

# 1. Setup Data for Maximization [cite: 383, 386-388]
obj_max <- c(6, 4) 
const.mat <- matrix(c(2, 2, 3, 1), byrow = TRUE, nrow = 2) 
const.dir_max <- c("<=", "<=") 
const.rhs <- c(120, 60) 

# 2. Solve Numerically [cite: 389, 402]
sol_max <- lp("max", obj_max, const.mat, const.dir_max, const.rhs) 

# 3. Output Results [cite: 390-391, 403-406]
cat("--- MAXIMIZATION RESULTS --- \n")
cat("Optimal x and y:", sol_max$solution, "\n") 
cat("Maximum Profit (Z):", sol_max$objval, "\n\n") 

# 4. Graphical Plot for Maximization [cite: 424-429]
x_vals <- seq(0, 100, length = 400) 
y1 <- (120 - 2 * x_vals) / 2 
y2 <- (60 - 3 * x_vals) 

plot(x_vals, y1, type="l", lwd=2, xlab="x", ylab="y", ylim=c(0, 100), xlim=c(0, 100), main="LPP Maximization")
lines(x_vals, y2, lwd=2) 

# 5. Define and Shade Feasible Region [cite: 430-433]
feasible_x_max <- c(0, 0, 20) 
feasible_y_max <- c(0, 60, 0) 
points(feasible_x_max, feasible_y_max, pch = 19) 
polygon(feasible_x_max, feasible_y_max, density = 24, col = "blue") 



# ------------------------------------------------------------------------------
# PART 2: MINIMIZATION LOGIC (Minimize Cost Z = 6x + 4y)
# ------------------------------------------------------------------------------

# 1. Setup Data for Minimization [cite: 467, 470-472]
obj_min <- c(6, 4) 
const.dir_min <- c(">=", ">=") # Changed direction to >= for minimum requirements

# 2. Solve Numerically [cite: 473, 496]
sol_min <- lp("min", obj_min, const.mat, const.dir_min, const.rhs) 

# 3. Output Results [cite: 474-475, 497-500]
cat("--- MINIMIZATION RESULTS --- \n")
cat("Optimal x and y:", sol_min$solution, "\n") 
cat("Minimum Cost (Z):", sol_min$objval, "\n\n") 

# 4. Graphical Plot for Minimization [cite: 478-483]
plot(x_vals, y1, type="l", lwd=2, xlab="x", ylab="y", ylim=c(0, 100), xlim=c(0, 100), main="LPP Minimization")
lines(x_vals, y2, lwd=2) 

# 5. Define and Shade Unbounded Feasible Region [cite: 484-487]
feasible_x_min <- c(0, 60, 100, 100) 
feasible_y_min <- c(100, 0, 0, 100) 
points(feasible_x_min, feasible_y_min, pch = 19) 
polygon(feasible_x_min, feasible_y_min, density = 24, col = "red")