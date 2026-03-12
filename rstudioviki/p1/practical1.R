# Practical 1 Questions and Answers



# Basic commands

# Q1 Perform arithmetic operations in R

a=10
b=5

a+b
a-b
a*b
a/b


# Q2 Assign values to variables and display them

x=20
y=15

x
y



# Array

# Q3 Create an array with elements from 1 to 10

arr=array(1:10)
arr


# Q4 Create a 2x3 array

arr2=array(1:6,dim=c(2,3))
arr2


# Q5 Create a 3D array

arr3=array(1:27,dim=c(3,3,3))
arr3



# List

# Q6 Create a list containing name age course

mylist=list(name="Prince",age=19,course="SYIT")
mylist


# Q7 Create a list with different data types

list2=list(10,"R Programming",TRUE,3.5)
list2



# Data frame

# Q8 Create student dataframe

name=c("A","B","C")
marks=c(80,85,90)

df=data.frame(name,marks)
df


# Q9 Create employee dataframe

emp_name=c("John","Sara","Mike")
salary=c(50000,60000,55000)
experience=c(3,5,4)

emp_df=data.frame(emp_name,salary,experience)
emp_df



# Matrix

# Q10 Create a 2x2 matrix

A=matrix(c(1,2,3,4),nrow=2)
A



# Matrix operations

# Q11 Matrix addition

B=matrix(c(5,6,7,8),nrow=2)
A+B


# Q12 Matrix multiplication

A %*% B


# Q13 Matrix transpose

t(A)


# Q14 Matrix inverse

solve(A)



# Combined example

# Q15 Demonstrate array list dataframe matrix

arr=array(1:10)
arr

mylist=list("Prince","SYIT",19)
mylist

name=c("A","B","C")
marks=c(80,85,90)
df=data.frame(name,marks)
df

A=matrix(c(1,2,3,4),nrow=2)
B=matrix(c(5,6,7,8),nrow=2)

A+B
A %*% B
t(A)
solve(A)