input <- "abracadabara"
str_sub(input, c(1,6), c(7,12))


library(sampling)
set.seed(263571)
s <-srswr(10, 26)
s

data <- read.csv('https://people.bu.edu/kalathur/datasets/test.csv')
data
names(data)
subset(data, data$Student =="S09")
mean(c(57 ,   69  ,  85  ,  73))
subset(data, data$Student =="S18")
mean(c(50  ,  69  ,  74 ,   58))
subset(data, data$Student =="S07")
mean(c( 62  ,  71  ,  82  ,  97))
subset(data, data$Student =="S02")
mean(c( 59   , 69  ,  77  ,  80))

mean(data$Quiz1)
mean(data$Quiz2)
mean(data$Quiz3)
mean(data$Quiz4)



s <- "This is you this is me"
p <- "\\is"
str_extract_all(s,p)

s1 <- "abracadabara"
str_replace_all(s1, "ab", "ba")

help("str_replace_all")

set.seed(321)

x <- c(98, 151, 201, 373, 387, 465, 557, 662, 716, 923)
pik <- inclusionprobabilities(x, 5)

s <- UPsystematic(pik)

t = head(LETTERS, 10)

t[s != 0]

