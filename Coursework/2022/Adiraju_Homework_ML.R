install.packages("tidyverse")

library("tidyverse")

d=read.csv("days.csv")

d
data=d$X7
hist(data, main="Histogram for Patient Hospital Stays for C. Difficile",
     xlab="Duration of Hospital Stays in Days",breaks=seq(1,15))
boxplot(d$X7)

resultmean <- mean(d$X7)
resultmean
resultmedian <- median(d$X7)
resultmedian

i=IQR(d$X7)
i
standarddeviation= sd(d$X7)
standarddeviation

Heading<- c("Mean", "Median", "Standard Deviation", "IQR")
Values <- c(mean(d$X7), median(d$X7),sd(d$X7), IQR(d$X7))

df= data.frame(Heading, Values)
df

dis <- table(df)
dis
fivenum(d$X7)
y <- pnorm(10, mean=5, sd=3, lower.tail = TRUE)
y
x <- pnorm(10, 5, 3, lower.tail = TRUE)- pnorm(3,5,3,lower.tail = FALSE)
x