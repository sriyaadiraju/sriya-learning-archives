#Problem 1
data <- read.csv("hw6-p1.csv")
head(data)
#logistic regression
names(data)
install.packages(glm)
library(glm)
data$Competitive <- factor(data$Competitive)
model <- glm(data$Competitive ~ data$ClosePrice + data$OpenPrice, data= data, family = "binomial")
summary(model)

#Just for calculations
logit <- 0.103781 * 30 + (-0.12477)*15
prob <- 1/(1+ exp(-logit))
prob


#Problem 3
df<-read.csv('hw6-p3.csv')
df <- data.frame(df)

df$class <- factor(df$class)


set.seed(31)

#spliting the dataset into training and testing

tr.idx <- sample(dim(df)[1], dim(df)[1]*0.66)
train <- df[tr.idx,]
test <- df[-tr.idx,]

library(caret)
library(RWeka)

  #Performing 10 fold cross validation 5 times 
train_control <- trainControl(method = "repeatedcv", number = 10, repeats = 5, 
                              summaryFunction = defaultSummary)
  #training J48 model using the train dataset
model3 <- train(class ~., data = train, method = "J48",
                trControl = train_control)

## use tuneLength
model <- train(class ~ ., data = train, method = "J48", trControl = train_control,
               tuneLength = 4
)
model
test_pred <- predict(model, newdata = test)
confusionMatrix(test_pred, test$class)

## use tuneGrid
J48Grid <-  expand.grid(C = c(0.01, 0.25, 0.5), M = (1:4))
model <- train(class ~ ., data = train, method = "J48", trControl = train_control,
               tuneGrid = J48Grid
)
model
test_pred <- predict(model, newdata = test)
confusionMatrix(test_pred, test$class)


#Problem 4
df<-read.csv('hw6-p3.csv')
df <- data.frame(df)

df$class <- factor(df$class)


set.seed(31)

#spliting the dataset into training and testing

tr.idx <- sample(dim(df)[1], dim(df)[1]*0.66)
train <- df[tr.idx,]
test <- df[-tr.idx,]
modelLookup("rpart")
model <- train(class ~ ., data = train, method = "rpart", trControl = train_control,
               tuneLength = 10)
model
plot(model)
test_pred <- predict(model, newdata = test)
confusionMatrix(test_pred, test$class)


#............................Problem 5


df<-read.csv('hw6-p3.csv')
df <- data.frame(df)

df$class <- factor(df$class)

modelLookup("knn")

set.seed(31)

#spliting the dataset into training and testing

tr.idx <- sample(dim(df)[1], dim(df)[1]*0.66)
train <- df[tr.idx,]
test <- df[-tr.idx,]

#Performing 10 fold cross validation 5 times 
train_control <- trainControl(method = "repeatedcv", number = 10, repeats = 5, 
                              summaryFunction = defaultSummary)
knnmodel <- train(class ~., data =train, method = "knn", trControl = train_control,
                   preProcess = c("center", "scale"),
                   tuneLength = 100)
#using tuneGrid 


knnmodel
plot(knnmodel)

#testing the model:
test_pred5 <- predict(knnmodel, newdata = test)
confusionMatrix(test_pred5, test$class)

