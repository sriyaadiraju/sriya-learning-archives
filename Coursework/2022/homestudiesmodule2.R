
prob(s, X1 + X2 > 6)
prob(s, X1 == 5 | X2 == 5)
sub1 <-subset(s, X1 == 5 | X2 == 5)
nrow(sub1)

sub2 <- subset(s, isin(s, c(2, 4), ordered = TRUE))
sub2

#Use rolldie() to create the sample space of rolling 2 dice. 
# Find the probability that an event will result in both dice having the same value. 
# Find the probability that an event will result in the sum of both dice being even. 
# Find the probability that the first dice will be a 4 or a 5. 
# Find the intersection of the second and third set of events described above. 
# Find the union of the first and second set of events described above. Show the R commands.

s <- rolldie(2, makespace = TRUE)
s
prob(s, X1 == X2)

sub4 <- subset(s, X1 %in% c(4,5))
sub4
prob(sub4)

outcomes <- rolldie(1)
outcomes
p <- rep(1/6 , times = 6)
p
probspace(outcomes, probs = p)

# Use the Prob() function and cards() function to answer the following questions. 
# Assume no jokers in the deck.
# What is the probability of drawing a Queen or King from a deck of cards?
# What is the probability of drawing a number between 3 and 5 inclusive that is also a heart?
# What is the probability of the union of the two events above? Show the R commands.

card <- cards(makespace = TRUE)
card
card1 <- subset(card, rank %in% c('Q', 'K'))
card1
prob(card1)
card2 <- subset(card, rank %in% 3:5 & suit == 'Heart')
card2
prob(card2)

union1 <- union(card1, card2)
prob(union1)