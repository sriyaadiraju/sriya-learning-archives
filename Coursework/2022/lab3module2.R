library(prob)
library(crayon)

encodeCard <- function(x) {
  rank <- substring(x, 1, nchar(x)-1)
  suit <- substring(x, nchar(x))
  if (suit == 'C')
    return (sprintf('%s%s', black(sprintf('%2s',rank)), black('\u2663')))
  else if (suit == 'S')
    return (sprintf('%s%s', black(sprintf('%2s',rank)), black('\u2660')))
  else if (suit == 'H')
    return (sprintf('%s%s', red(sprintf('%2s',rank)), red('\u2665')))
  else if (suit == 'D')
    return (sprintf('%s%s', red(sprintf('%2s',rank)), red('\u2666')))
  else
    return('--')
}

cat(encodeCard('10D'))
cat(encodeCard('3H'))
cat(encodeCard('3S'))
cat(encodeCard('QS'))



M <- read.csv('http://people.bu.edu/kalathur/datasets/poker3.csv')

printResults <- function (x) {
  for (i in 1:nrow(x)) {
    card1 <- x[i,1]
    card2 <- x[i,2]
    card3 <- x[i,3]
    
    result <- sprintf('%4d) %4s  %4s  %4s', i, 
                      encodeCard(card1),
                      encodeCard(card2),
                      encodeCard(card3))
    cat(result, '\n')
  }
}

head(M)
printResults(head(M))

choose(52, 3) ==nrow(M)

printResults(M[c( 900, 2800, 11000, 16000, 22000)])



isThreeOfKind <- function (x) {
  ranks <- substring(x, 1, nchar(x)-1)
  all(ranks == ranks[1])
  
}
isThreeOfKind(c('10D', '10H', '10S')) 
isThreeOfKind(c('KC', 'KH', 'KD'))



result1 <- apply(M, 1, isThreeOfKind)
result1
sum(result1)
100 * sum(result1)/  nrow(M)
round(100 * sum(result1)/  nrow(M) , 2)

M[result1, ]
printResults(M[result1, ])

nRank <- 2:14
names(nRanks) <- c(2:10, 'J', 'Q', 'K', 'A')
nRank

isStraightFlush <- function (x) {
  ranks <- substring(x, 1, nchar(x) -1)
  suits <- substring(x, nxhar(x))
  
  sortedDiffs <- diff(sort(nRanks[ranks]))
  
  all(suits == suits[1] ) & (
    all(sortedDiffs == 1) | 
      isin(rank, c('A', '2', '3'))
  )
}

isStraightFlush(c('2D', '3D', '4D')) 
isStraightFlush(c('10H', 'JH', 'QH')) 
isStraightFlush(c('AS', '2S', '3S')) 
isStraightFlush(c('2D', '3D', '8D')) 
isStraightFlush(c('AS', '2C', '3H'))

result2 <- apply(M, 1, isStraightFlush)
sum(result2)