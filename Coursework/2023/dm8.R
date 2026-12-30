data <- read.csv("hw8.csv")
head(mine, 5)
names(mine)
library(arules)
library(arulesViz)
#----------------------------------------------#
#1
L <- apriori(mine, parameter = list(support =0.5), target = "frequent itemsets")
summary(L)
inspect(L)
#2
inspect(sort(L, by = "support")[1:5])
 L_df <- as(L, "data.frame")
L_df[L_df$items=="{milk}", ]

# Mine all frequent itemsets with the minimum support = 0.5% and include the screenshot of the summary in your submission.
frequent_itemsets <- apriori(data, parameter = list(support = 0.005), target = "frequent itemsets")
summary(frequent_itemsets)
inspect(frequent_itemsets)

#(2)
top_frequent_itemsets <- inspect(sort(frequent_itemsets, by = "support")[1:5])

#3 
frequent_1_itemsets <- apriori(data, parameter = list(support = 0.005, minlen = 1, maxlen = 1), target = "frequent itemsets")
summary(frequent_1_itemsets)
top_frequent_1_itemsets <- inspect(sort(frequent_1_itemsets, by = "support")[1:5])

#(4).
frequent_2_itemsets <- apriori(data, parameter = list(support = 0.005, minlen = 2, maxlen = 2), target = "frequent itemsets")
summary(frequent_2_itemsets)
top_frequent_2_itemsets <- inspect(sort(frequent_2_itemsets, by = "support")[1:5])

#(5).
frequent_3_itemsets <- apriori(data, parameter = list(support = 0.005, minlen = 3, maxlen = 3), target = "frequent itemsets")
summary(frequent_3_itemsets)
top_frequent_3_itemsets <- inspect(sort(frequent_3_itemsets, by = "support", decreasing = TRUE)[1])

#(6). 
frequent_4_itemsets <- apriori(data, parameter = list(support = 0.005, minlen = 4, maxlen = 4), target = "frequent itemsets")
summary(frequent_4_itemsets)
top_frequent_4_itemsets <- inspect(sort(frequent_4_itemsets, by = "support", decreasing = TRUE)[1])

#(7). 
rules <- apriori(data, parameter = list(support =0.005, confidence = 0.2), target = "rules")
summary(rules)
inspect(rules)

#(8).
top_confidence_rules <- inspect(sort(rules, by = "confidence", decreasing = TRUE)[1:5])

#(9). 
top_support_rules <- inspect(sort(rules, by = "support", decreasing = TRUE)[1:5])

#(10). 
yogurt<= subset(rules, items %in% "yogurt")
inspect(yogurt)
