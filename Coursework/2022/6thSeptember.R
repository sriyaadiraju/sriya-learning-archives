x <- 10
y <- 2
x+y


x <- rnorm(1000, 60, 5)
hist(x)

x <- rnorm(1000, 0, 1)
hist(x)
sum(x >= 0)