# --- CSV DATA (emp.csv) ---
# id,ename,desg,sal,exp
# 1,krish,admin,250000,5
# 2,rishabh,engineer,25000,4
# 3,rishi,developer,50000,3
# 4,rahul,developer,100000,1
# 5,harsh,developer,60000,5
# 6,dev,developer,150000,8
# 7,riya,hr,75000,5
# 8,yojit,seniordev,200000,10
# 9,raghav,dataanalyst,80000,2
# 10,krishna,webdev,60000,2

# Install and load the library required for the %>% pipe operator
# install.packages("dplyr")
library(dplyr)

setwd("c:/users/user-1/krish_sy")
df_emp = read.csv("emp.csv")
df_emp

sal = df_emp$sal
mean(sal)
median(sal)

get_mode = function(x){
  unique_vals = unique(x)
  unique_vals[which.max(tabulate(match(x, unique_vals)))]
}
get_mode(sal)

exp = df_emp$exp
mean(exp)
median(exp)
get_mode(exp)

df_emp %>% filter(df_emp$sal > 75000)
df_emp %>% filter(df_emp$exp >= 5)
df_emp %>% filter(df_emp$sal > 75000, df_emp$exp >= 5)
df_emp %>% filter(df_emp$sal > 75000 | df_emp$exp >= 5)
df_emp %>% filter(df_emp$desg %in% c("admin", "developer"))

hist(sal, 
     col = "hotpink", 
     border = "purple", 
     breaks = 5, 
     main = "Distribution of Employee salary", 
     xlab = "salary", 
     ylab = "number of employees")

lines(density(sal), 
      col = "red", 
      lwd = 2)

boxplot(df_emp$exp, 
        horizontal = TRUE, 
        main = "EXPERIENCE", 
        xlab = "years")

boxplot(df_emp$sal, 
        horizontal = TRUE, 
        main = "salary")





        # --- CSV DATA (emp.csv) --- pie chart 
# id,ename,desg,sal,exp
# 1,krish,admin,250000,5
# 2,rishabh,engineer,25000,4
# 3,rishi,developer,50000,3
# 4,rahul,developer,100000,1
# 5,harsh,developer,60000,5
# 6,dev,developer,150000,8
# 7,riya,hr,75000,5
# 8,yojit,seniordev,200000,10
# 9,raghav,dataanalyst,80000,2
# 10,krishna,webdev,60000,2

library(dplyr)

setwd("c:/users/user-1/krish_sy")
df_emp = read.csv("emp.csv")
df_emp

sal = df_emp$sal
mean(sal)
median(sal)

get_mode = function(x){
  unique_vals = unique(x)
  unique_vals[which.max(tabulate(match(x, unique_vals)))]
}
get_mode(sal)

exp = df_emp$exp
mean(exp)
median(exp)
get_mode(exp)

df_emp %>% filter(df_emp$sal > 75000)
df_emp %>% filter(df_emp$exp >= 5)
df_emp %>% filter(df_emp$sal > 75000, df_emp$exp >= 5)
df_emp %>% filter(df_emp$sal > 75000 | df_emp$exp >= 5)
df_emp %>% filter(df_emp$desg %in% c("admin", "developer"))

hist(sal, 
     col = "hotpink", 
     border = "purple", 
     breaks = 5, 
     main = "Distribution of Employee salary", 
     xlab = "salary", 
     ylab = "number of employees")

lines(density(sal), 
      col = "red", 
      lwd = 2)

boxplot(df_emp$exp, 
        horizontal = TRUE, 
        main = "EXPERIENCE", 
        xlab = "years")

boxplot(df_emp$sal, 
        horizontal = TRUE, 
        main = "salary")

# --- Pie Chart Section ---
# Count occurrences of each designation
desg_counts = table(df_emp$desg)

# Create the pie chart
pie(desg_counts, 
    main = "Employee Designation Distribution", 
    col = rainbow(length(desg_counts)))



    # --- Barplot & Pie Chart --- given data
months = c("January", "feb", "Mar", "Apr", "May")
rev = c(1500, 6000, 5000, 7800, 9000)

# Create Barplot
barplot(rev, names.arg = months, 
        main = "revenue of company", 
        xlab = "Months", 
        ylab = "Revenue", 
        col = "blue")

# Create Pie Chart
pie(rev, labels = months, 
    main = "revenue of company", 
    col = rainbow(length(rev)))

# --- Line Plot ---
m = 1:12
r = c(1000, 5670, 7890, 6456, 3455, 1500, 6000, 5000, 7800, 9000, 8900, 1200)

plot(m, r, 
     type = "l", 
     main = "Revenue of Company", 
     xlab = "Month", 
     ylab = "Revenue", 
     lwd = 2)