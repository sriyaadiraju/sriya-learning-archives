install.packages("tidyverse")
library("tidyverse")
c_d <- read.csv("canadian_data.csv")
c_d
nrow(c_d)
names(c_d)
##########
attach(c_d)
plot( Education.Level..years., Prestige.Score, main = "Scatterplot: Score Vs Years", xlab = "Education Years", ylab = "Score")
cor(Prestige.Score, Education.Level..years.)
#############
score_model <- lm(Prestige.Score~Education.Level..years.)
score_model
abline(score_model)
##############
residual <- resid(score_model)
residual
plot( Education.Level..years., residual, xlab ="Education Years" )
abline(0,0)
hist(residual)
boxplot(residual, plot = FALSE)
boxplot(Education.Level..years.)
boxplot(Prestige.Score)
##############
#education, income, percentage of women 
score_mlr <- data.frame(Education.Level..years., Percent.of.Workforce.that.are.Women, Income....)
cor(score_mlr)
pairs(score_mlr)
###########
score_mlr_model <- lm(Prestige.Score ~ Education.Level..years. + Percent.of.Workforce.that.are.Women + Income...., data = c_d)
score_mlr_model
summary(score_mlr_model)

qf(.95, df1= 3, df2=98)
##################
qt(0.975, df=98)
confint(score_mlr_model, level= 0.95)
summary(score_mlr_model)
########
resid(score_mlr_model)
plot(fitted(score_mlr_model), resid(score_mlr_model), axes = TRUE, frame.plot=TRUE, xlab="Fitted Values", ylab= "Residual")
abline(0,0)
hist(resid(score_mlr_model), xlab = "Residuals", main = "Histogram for the Residual Model")
