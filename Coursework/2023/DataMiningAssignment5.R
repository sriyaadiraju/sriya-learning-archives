library(rpart.plot)
library(rpart)
library(caret)

install.packages("rpart.plot")
d <- read.csv("Iris.csv")
df = data.frame(d)
head(df)

df$Species <- factor(df$Species)
set.seed(123)
tr.idx <- sample(dim(df)[1], dim(df)[1]*0.66)
train <- df[tr.idx,]
test <- df[-tr.idx,]
# build fully grown tree
rpart.tree <- rpart(Species ~ ., data = train, method = "class", minsplit=1, cp = 0, parms = list(split = "information"))
# plot the full tree (overfitted) prp(rpart.tree)
prp(rpart.tree)

#Accuracy of the fully grown tree tested on the trainng dataset
pred <- predict(rpart.tree, newdata = train, type="class")
pred
performance_measure <- confusionMatrix(data = pred , reference =train$Species)
performance_measure

#Accuracy of the fully grown tree tested on the testing dataset
pred1 <- predict(rpart.tree, newdata = test, type="class")
pred1
performance_measure1 <- confusionMatrix(data = pred1, reference =test$Species)
performance_measure1

#Pruned tree created using the best CP
best <- rpart.tree$cptable[which.min(rpart.tree$cptable[, "xerror"]), "CP"]
print(best)
# best cp is 0 

pruned.tree <- prune(rpart.tree, cp=best)
prp(pruned.tree)

#Prunned tree accuracy on training 
pred2 <- predict(pruned.tree, newdata = train, type="class")
pred2
performance_measure2 <- confusionMatrix(data = pred2 , reference =train$Species)
performance_measure2

#Prunned tree of the fully grown tree tested on the testing dataset
pred3 <- predict(pruned.tree, newdata = test, type="class")
pred3
performance_measure3<- confusionMatrix(data = pred3, reference =test$Species)
performance_measure3
