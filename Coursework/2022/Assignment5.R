install.packages("tidyverse")
library("tidyverse")
d <- read.csv("subjectIQ.csv")
d

#############################Solution1
physics <- subset(d, d$group == 'Physics student')
physics
nphysics <- nrow(physics)
nphysics #15


chemistry <- subset(d, d$group =='Chemistry student')
chemistry
nchem <- nrow(chemistry)
nchem #15

math <- subset(d, d$group == 'Math student')
math
nmath <- nrow(math)
nmath #15

nrow(d) #45

#summary of the entire dataset
summary(d)

byiq <- aggregate(d$iq, by = list(d$group), summary)
byage <- aggregate(d$age, by = list(d$group), summary)

boxplot(iq~group, data=d, main="IQ by Student Group", xlab="group",  ylab="IQ")
boxplot(age~group, data=d, main="Age by Student Group", xlab="group",  ylab="Age")

##############################Solution 2
qf(.95, df1= 2, df2= 42)

is.factor(d$group)
m <- aov(d$iq~d$group, data=d)
summary(m)

TukeyHSD(m)
###############################Solution 3
d$g0 <- ifelse(d$group=='Chemistry student', 1, 0) 
d$g1 <- ifelse(d$group=='Math student', 1, 0)
d$g2 <- ifelse(d$group=='Physics student', 1, 0)
my.model<- lm(iq ~ d$g1 + d$g2, data= d)
my.model
summary(my.model)
d
###############################Solution 4
attach(d)
b <- anova(lm(iq~group+age))
summary(b)
c <- lm(iq~group+age)
summary(c)

qf(.95, df1= 1, df2= 42)
qf(.95, df=4, df2=200)
mean(iq == group['Chemistry student'])
chem <- (iq[group == 'Chemistry student'])
chem
phy <- (iq[group == 'Physics student'])
x <- mean(chem)-mean(phy)
abs(x)
y <- sd(chem)-sd(phy)
abs(y)

chem.age <- (age[group=='Chemistry student'])

phy.age <- (age[group=='Physics student'])

z <- sd(chem.age)-sd(phy.age)

abs(z)

is.factor(iq)
factor(iq)
factor(group)

qf(.95, df1= 5, df2= 220)

