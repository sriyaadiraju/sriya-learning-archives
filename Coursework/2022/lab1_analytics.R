scores <- c(80, 83, 78, 75, 77, 83, 83, 79)
scores
min(scores)
which.min(scores)
max(scores)
which.max(scores)


scores <- c(80, 83, 78, 75, 77, 83, 83, 79)
y <- which(scores == max(scores))
y
paste("Student#", ":", y)



x <- c(65,-92,-87,42,-54,4,95,-20,38,-75,-57,69,-61,39,-84,-59,31,-40,100,68,70) 
x[x > 0]
which(x > 0)
all(x >0)
any(x >0)
sum(x>0)
sum(x[x>0])
sum(x)


prices <- c(1000,1065,973,886,928,874,878,973,953,991,916,859,928,867, 906,822,763,794,754,854,922,992) 
target <- 950

which(abs(prices-target) <= 25)
prices[abs(prices-target) <= 25]

