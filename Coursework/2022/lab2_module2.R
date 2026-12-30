library(prob)
Prob <- prob::prob
forbes <- read.csv("https://people.bu.edu/kalathur/datasets/forbes.csv")
A <- 
  
 n

B <- subset(forbes, country == "United States")
#probability A
nrow(A)/N

#probability B
nrow(B)/N

#P A given B
A_given_B <- subset( B, worth >= 25000)
nrow(A_given_B)/nrow(B)

# P B given A
B_given_A <- subset(A, country =="United States")
nrow(B_given_A)/nrow(A)


forbes$probs <- 1/N
prob(A)
prob(B)

Prob(A, given=B)
Prob(B, given=A)
#P(a/b) = P(a) * P(b/a) /p(b)
prob(A, given = B) <- Prob(A) * prob(B, given = A)/prob(B)

prob(B, given = A) <- Prob(B) * prob(A, given = B)/prob(A)   
