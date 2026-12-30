install.packages("tidyverse")
library("tidyverse")
salarydata <- read.csv("CEO_salary.csv")
salarydata
attach(salarydata)

xbar <- mean(age)
sx <- sd(age)
ybar <- mean(salary)
sy <- sd(salary)
r <- cor(age, salary)
beta1 <- r*sy/sx
beta0 <- ybar - beta1*xbar
beta1
beta0
xbar
ybar

plot(age, salary, main= "Data", xlab = "Age", ylab = "Salary")
m <- lm(age ~ salary)
m
summary(m)
#add the regression line
abline(a=beta0, b=beta1, lty= 3, col="blue", lwd=2)
confint(m, level= 0.90)