# Basic commands

a=10
b=5

a+b
a-b
a*b
a/b



# Array

arr=array(1:10)
arr

arr2=array(1:6,dim=c(2,3))
arr2

arr3=array(1:27,dim=c(3,3,3))
arr3



# List

mylist=list(name="Prince",age=19,course="SYIT")
mylist

list2=list(10,"R Programming",TRUE,3.5)
list2



# Data frame

name=c("A","B","C")
marks=c(80,85,90)

df=data.frame(name,marks)
df

emp_name=c("John","Sara","Mike")
salary=c(50000,60000,55000)
experience=c(3,5,4)

emp_df=data.frame(emp_name,salary,experience)
emp_df



# Matrix

A=matrix(c(1,2,3,4),nrow=2)
A

B=matrix(c(5,6,7,8),nrow=2)
B



# Matrix operations

A+B

A %*% B

t(A)

solve(A)