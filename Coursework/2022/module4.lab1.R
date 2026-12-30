#solution1

p<- 0.4
#3rd attempt
(1-p)*(1-p)*p
dgeom(2, prob=p)

#solution2

#max 10 attempts 
pmf<- dgeom(0:9, prob = p)
plot(0:9,pmf, type = 'h')

#solution3
#p(x <= 3)
pgeom(2, prob=p)
sum(dgeom(0:2, prob=p))


#solution 4 quantile function 
cumsum(pmf)
qgeom(0.85, prob=p) +1 #total number
#total failures would be 3

#solution 5
y <- rgeom(1000, prob=p)
y
table(y)
barplot(table(y))
