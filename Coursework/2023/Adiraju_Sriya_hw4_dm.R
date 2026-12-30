data <- read.csv("mushroom_p4.csv")
data
#1 
sum(is.na(data))   
attach(data)
data[data == "?"] <- NA
data <- na.omit(data)
sum(is.na(data))
#2

#no missing values in the dataset so modification is needed


#3 Convert Class into factor

data$class <- factor(data$class)
str(data$class)
names(data)
#4 Split the dataset into training and test sets with the 66%-34% ratio

      #setting the seed for reproducitibity 
library(caret)
set.seed(123)
trainIndex <- createDataPartition(data$class, p=0.66, list=FALSE)
training <- data[trainIndex, ]
testing <- data[-trainIndex,]


#5 Building a Naive Bayes Model: #6 Testing #7 accuracy
library(e1071)
model.nb <- naiveBayes(class ~., data=training)
model.nb

new <- predict(model.nb, testing, type= "class")
new

performance <- confusionMatrix(data=new, reference = testing$class)
performance

##################problem 5

    #1
d <- read.csv("mushroom_p5.csv")
d

names(d)
d$cap.shape <- factor(d$cap.shape)
d$cap.color <- factor(d$cap.color)
d$does.bruise.or.bleed <- factor(d$does.bruise.or.bleed)
d$gill.color <- factor(d$gill.color)
d$stem.color <- factor(d$stem.color)
d$has.ring <- factor(d$has.ring)
d$ring.type<- factor(d$ring.type)
d$has.ring <- factor(d$has.ring)
d$habitat <- factor(d$habitat)
d$season<- factor(d$season)
d$class <- factor(d$class)

    #2
set.seed(123)
trainI <- createDataPartition(d$class, p=0.66, list=FALSE)
train <- data[trainI, ]
test<- data[-trainI,]

  #3
library(RWeka)
install.packages("RWeka")
fit <- J48(d$class ~., data=d)
summary(fit)

system("java -version")

predict <- predict(fit, test)
head(predict)

cm<-confusionMatrix(predict, test$class)
cm
#To find accuracy
percent<- (cm$overall["Accuracy"] * 100)
percent




