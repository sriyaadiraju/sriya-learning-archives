#Solution1

install.packages("tidyverse")
library("tidyverse")
p <- read.csv("pcaloriecopy.csv")
np <- read.csv("npcaloriecopy.csv")
#set directory using session>>Set Working Directory>>Choose Directory>>Downloads
p #columnone --> column name
np #columntwo --> column name
summary(p)
summary(np)

hist(p$columnone, main = "Histogram of Participants", xlab = "Calorie Intake", xlim = c(200, 700))
hist(np$columntwo, main= "Histogram of Non-Participants", xlab= "Calorie Intake", xlim = c(100, 700))

var(p) #variance ---> 14765.6
var(np) #variance  ------> 17726.07

#solution2

#participants n= 25 therefore, t-distribution
#critical value
criticalval <- qt(0.05, 24)
cv <- abs(criticalval)
cv


t.test(p, mu=425, alternative = "two.sided")



#solution3

t.test(p, conf.level = 0.90)


#solution4
#degrees of freedom = 22+25-2=45
criticalval2 <- qt(0.05, 45)
cv2 <- abs(criticalval2)
cv2

t.test(p, np)
