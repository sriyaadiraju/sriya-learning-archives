forbes <- read.csv("https://people.bu.edu/kalathur/datasets/forbes.csv")
forbes
female <- subset(forbes, forbes$gender == 'F')
nrow(female)
t <- nrow(forbes)
n <- 5
p <- nrow(female)/nrow(forbes)
p
#P(X= 2)
choose(5, 2)*p^2*(1-p)^3
dbinom(2, size=5, prob=p)

#P(X <=2)
pbinom(2, size = 5, prob=p)
sum(dbinom(0:2, size=5, prob=p))


#at least 3
pbinom(2, size = 5, prob=p, lower.tail = FALSE)
1-pbinom(2, size = 5, prob=p)
1-sum(dbinom(0:2, size=5, prob=p))


#Geometric

#P(X=2) means two failures till 3rd one is success
dgeom(2, prob=p)


#Negative binomial
#r=3
#P(X=2) two fails till 3rd success
choose(4,2) * (1-p)^2 * p^3
dnbinom(2, size=3, prob = p)



