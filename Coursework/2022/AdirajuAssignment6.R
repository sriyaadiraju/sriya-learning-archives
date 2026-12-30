install.packages("tidyverse")
library("tidyverse")
library(dplyr)
data.health <- read.csv("tempandheartrate.csv")
data.health
typeof(data.health)
###########################################

data.health <- tbl_df(data.health)
data.health
data.health <- data.health %>% mutate(temp_level = if_else(data.health$temp >= 98.6, 1, 0))
data.health
head(data.health)
attach(data.health)
###########################################

#Summarize the data relating to body temperature level by sex. 

summary1 <- data.health %>% group_by(sex) %>% summarise(sd=sd(temp), mean = mean(temp), Q1 =
                                               quantile(temp)[2], Q3 = quantile(temp)[4],
                                             median = median(temp), minimum = min(temp),
                                             maximum = max(temp)) 
summary1$iqr <- summary1$Q3-summary1$Q1
summary1

################################################



m <- glm(data.health$temp_level~data.health$sex, family = binomial)
summary(m)


################################################

m<-glm(data.health$temp_level~data.health$sex+data.health$Heart.rate,family=binomial)
summary(m)

################################################
m1 <- glm(temp_level~sex + heartRate, family = binomial)
summary(m1)
wald.test(b=coef(m1), Sigma=vcov(m1), Terms = 2:3)
exp(coef(m1)[3]*10)
roc(temp_level~sex+heartRate)

plot(m)


