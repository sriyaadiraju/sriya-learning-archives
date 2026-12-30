
#Solution 1
install.packages("tidyverse")
library("tidyverse")
mealdata <- read.csv("mealwithmercury.csv")
mealdata
attach(mealdata)
plot(mealdata$Number.of.Meals.containing.Fish, mealdata$Total.Mercury.in.mg.g, main ="Number of Meals vs Mercury content",xlab = "Number of Meals with fish", ylab ="Total Mercury content in mg/g", pch =18, col="red",xlim = c(0,20), ylim = c(0,10) )

#Solution2
cor(mealdata$Number.of.Meals.containing.Fish, mealdata$Total.Mercury.in.mg.g)

#Solution3
xbar <- mean(mealdata$Number.of.Meals.containing.Fish)
sx <- sd(mealdata$Number.of.Meals.containing.Fish)
ybar <- mean(mealdata$Total.Mercury.in.mg.g)
sy <- sd(mealdata$Total.Mercury.in.mg.g)
r <- cor(mealdata$Number.of.Meals.containing.Fish, mealdata$Total.Mercury.in.mg.g)
beta1 <- r*sy/sx
beta0 <- ybar - beta1*xbar
beta1
beta0
xbar
ybar

#create a model object
m <- lm(mealdata$Number.of.Meals.containing.Fish ~ mealdata$Total.Mercury.in.mg.g)
m
#add the regression line
abline(a=beta0, b=beta1, lty= 3, col="blue", lwd=2)


#Solution 5
qf(0.9,df1=1,df2=2)

anova(m)
var.test(sx,sy)
r*r
r

confint(m, level= 0.90)
