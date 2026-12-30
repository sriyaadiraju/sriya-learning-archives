install.packages("tidyverse")
library("tidyverse")
studentdata <- read.csv("students.csv")
studentdata

xbar <- mean(studentdata$hours)
sx <- sd(studentdata$hours)
ybar <- mean(studentdata$score)
sy <- sd(studentdata$score)
r <- cor(studentdata$hours, studentdata$score)
beta1 <- r*sy/sx
beta0 <- ybar - beta1*xbar
beta1
beta0
xbar
ybar
plot(studentdata$hours, studentdata$score, main= "Student", xlab = "Hours", ylab = "Score")
m <- lm(studentdata$hours ~ studentdata$score)
m
#add the regression line
abline(a=beta0, b=beta1, lty= 3, col="blue", lwd=2)
confint(m, level= 0.90)
