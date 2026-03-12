LINEAR PROGRAMMING QUESTION
# ==============================================================================

library(lpSolve)

# ------------------------------------------------------------------------------
# QUESTION 1: FURNITURE PRODUCTION (MAXIMIZATION)
# PROBLEM: A carpenter makes tables (x) and chairs (y). A table gives $50 profit 
# and a chair gives $30. Constraints: 2 hours of sawing per table and 1 hour per 
# chair (Max 40 hours). 1 hour of assembly per table and 1 hour per chair (Max 25 hours).
# Maximize Z = 50x + 30y subject to: 2x + y <= 40 and x + y <= 25.
# ------------------------------------------------------------------------------
obj1 <- c(50, 30)
mat1 <- matrix(c(2, 1, 
                 1, 1), byrow = TRUE, nrow = 2)
dir1 <- c("<=", "<=")
rhs1 <- c(40, 25)

sol1 <- lp("max", obj1, mat1, dir1, rhs1)

cat("--- Q1: FURNITURE PRODUCTION --- \n")
cat("Optimal Tables (x) and Chairs (y):", sol1$solution, "\n")
cat("Maximum Profit (Z):", sol1$objval, "\n\n")


# ------------------------------------------------------------------------------
# QUESTION 2: ADVERTISING CAMPAIGN (MAXIMIZATION WITH GRAPH)
# PROBLEM: Maximize audience reach Z = 40x + 50y (thousands) where x is Social 
# Media ads and y is Newspaper ads. Constraints: $200 per x and $300 per y 
# (Total Budget $6000). Time constraint: 1 hour per x and 2 hours per y (Max 30 hours).
# ------------------------------------------------------------------------------
obj2 <- c(40, 50)
mat2 <- matrix(c(200, 300, 
                 1, 2), byrow = TRUE, nrow = 2)
dir2 <- c("<=", "<=")
rhs2 <- c(6000, 30)

sol2 <- lp("max", obj2, mat2, dir2, rhs2)

cat("--- Q2: ADVERTISING CAMPAIGN --- \n")
cat("Optimal Ads (Social Media, Newspaper):", sol2$solution, "\n")
cat("Max Audience Reach:", sol2$objval, "\n\n")

# GRAPHICAL PART FOR Q2
x_vals <- seq(0, 40, length = 400)
y1 <- (6000 - 200 * x_vals) / 300
y2 <- (30 - x_vals) / 2

plot(x_vals, y1, type="l", lwd=2, ylim=c(0, 30), xlim=c(0, 40), main="Q2: Advertising Feasible Region")
lines(x_vals, y2, col="blue", lwd=2)
polygon(c(0, 0, 30, 30), c(0, 15, 0, 0), density = 20, col = "gray") # Shading


# ------------------------------------------------------------------------------
# QUESTION 3: DIET REQUIREMENT (MINIMIZATION)
# PROBLEM: Minimize cost Z = 5x + 8y for two food types. 
# Requirements: 2 units of Vitamin A per x and 4 units per y (Min 20 units). 
# 3 units of Vitamin B per x and 2 units per y (Min 18 units).
# ------------------------------------------------------------------------------
obj3 <- c(5, 8)
mat3 <- matrix(c(2, 4, 
                 3, 2), byrow = TRUE, nrow = 2)
dir3 <- c(">=", ">=")
rhs3 <- c(20, 18)

sol3 <- lp("min", obj3, mat3, dir3, rhs3)

cat("--- Q3: DIET REQUIREMENT (MINIMIZATION) --- \n")
cat("Optimal Food Units (x, y):", sol3$solution, "\n")
cat("Minimum Cost (Z):", sol3$objval, "\n\n")


# ------------------------------------------------------------------------------
# QUESTION 4: CHEMICAL BLENDING (MINIMIZATION)
# PROBLEM: A firm blends two chemicals x and y to produce a liquid. 
# Cost is $10 for x and $12 for y. Requirements: 
# Chemical x + 2*Chemical y >= 80 (Strength)
# 3*Chemical x + Chemical y >= 60 (Stability)
# ------------------------------------------------------------------------------
obj4 <- c(10, 12)
mat4 <- matrix(c(1, 2, 
                 3, 1), byrow = TRUE, nrow = 2)
dir4 <- c(">=", ">=")
rhs4 <- c(80, 60)

sol4 <- lp("min", obj4, mat4, dir4, rhs4)

cat("--- Q4: CHEMICAL BLENDING --- \n")
cat("Optimal Chemical Mix (x, y):", sol4$solution, "\n")
cat("Minimum Mixing Cost:", sol4$objval, "\n\n")


# ------------------------------------------------------------------------------
# QUESTION 5: TRANSPORTATION LOGISTICS (MAXIMIZATION)
# PROBLEM: A delivery company wants to maximize the number of items delivered 
# Z = 100x + 120y. Constraints: Truck space 5 sq.ft per x and 8 sq.ft per y 
# (Total 400 sq.ft). Loading time 2 min per x and 3 min per y (Total 120 min).
# ------------------------------------------------------------------------------
obj5 <- c(100, 120)
mat5 <- matrix(c(5, 8, 
                 2, 3), byrow = TRUE, nrow = 2)
dir5 <- c("<=", "<=")
rhs5 <- c(400, 120)

sol5 <- lp("max", obj5, mat5, dir5, rhs5)

cat("--- Q5: TRANSPORTATION LOGISTICS --- \n")
cat("Optimal Deliveries (x, y):", sol5$solution, "\n")
cat("Max Items Delivered:", sol5$objval, "\n")

# GRAPHICAL PART FOR Q5
y3 <- (400 - 5 * x_vals) / 8
y4 <- (120 - 2 * x_vals) / 3

plot(x_vals, y3, type="l", lwd=2, ylim=c(0, 60), xlim=c(0, 80), main="Q5: Logistics Feasible Region")
lines(x_vals, y4, col="red", lwd=2)
polygon(c(0, 0, 60, 60), c(0, 40, 0, 0), density = 15, col = "lightblue")