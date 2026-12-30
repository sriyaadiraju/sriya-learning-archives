
forbes <- read.csv("https://people.bu.edu/kalathur/datasets/forbes.csv")
forbes

nrow(forbes)

sum(forbes$worth >= 25000) / nrow(forbes)
sum(forbes$worth >= 25000)

forbes$probs <- 1/nrow(forbes)
forbes

prob(forbes, worth >=25000)

sum(forbes$country == "United States") 
sum(forbes$country == "United States") / nrow(forbes)

prob(forbes, country == "United States")

prob(forbes, gender == "F", given = country == "United States")
prob(forbes, gender =="M")

