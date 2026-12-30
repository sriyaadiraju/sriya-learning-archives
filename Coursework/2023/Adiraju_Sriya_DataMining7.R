library(caret)
library(rsample)
library(RWeka)
library(rpart)
library(MASS)
library(kernlab)
library(pROC)
library(nnet)
################################ Problem 1
df<-read.csv('hw7.csv')
head(df)
df$survival_status <- as.factor(df$survival_status)
split <- initial_split(df, prop = 0.66, strata = survival_status)
train <- training(split); train
test <- testing(split); test


ctrl <- trainControl(method = "CV", number = 10,
                     summaryFunction = twoClassSummary,
                     classProbs = TRUE,
                     savePredictions = TRUE)
## size: number of units in the hidden layer
## decay: parameter for weight decay; also referred to as L2 regularization
nnetGrid <- expand.grid(size = 1:10, decay = c(0, .1, 1, 2))

set.seed(31)
nnetFit <- train(x = train[, -10], 
                 y = train$survival_status,
                 method = "nnet",
                 metric = "ROC",
                 preProc = c("center", "scale"),
                 tuneGrid = nnetGrid,
                 trace = FALSE,
                 maxit = 100,
                 MaxNWts = 1000,
                 trControl = ctrl)

nnetFit
# print best parameter values
cat("Best size:", nnetFit$bestTune$size, "\n")
cat("Best decay:", nnetFit$bestTune$decay, "\n")

# nnetFit$bestTune
plot(nnetFit)
# nnetFit$pred
nnetFit$pred <- merge(nnetFit$pred,  nnetFit$bestTune)
# nnetFit$pred


# fit final model using best parameter values
final_model <- nnet(survival_status ~ ., size = nnetFit$bestTune$size, 
                    decay = nnetFit$bestTune$decay, data = train)


test_pred <- predict(final_model, newdata = test, type = "class")
test_pred <- as.factor(test_pred)


# create confusion matrix
conf_matrix <- confusionMatrix(test_pred, test$survival_status)
print(conf_matrix)
nnetCM <- confusionMatrix(nnetFit)
nnetCM

nnetRoc <- roc(response = nnetFit$pred$obs,
               predictor = nnetFit$pred$Y,
               levels = rev(levels(nnetFit$pred$obs)))

plot(nnetRoc, main ="ROC curve", print.auc=TRUE)

############################# Problem 2

set.seed(31)

train_control <- trainControl(method = "repeatedcv", number = 10, 
                              summaryFunction = defaultSummary)
svmGrid <-  expand.grid(sigma = seq(0.1, 0.4, by = 0.05), C = seq(1.0, 2.0, by = 0.1))

model <- train(survival_status ~ ., data = train, method = "svmRadial",
               preProc = c("center", "scale"),
               trControl = train_control, tuneGrid = svmGrid)
model
plot(model)

# print best parameter values
cat("Best C:", model$bestTune$C, "\n")
cat("Best SIgma:", model$bestTune$sigma, "\n")

pred <- predict(model, test)
cm <- confusionMatrix(pred, test$survival_status)
cm

################################# Problem 3

df<-read.csv('hw7.csv')
head(df)
df$survival_status <- as.factor(df$survival_status)
split <- initial_split(df, prop = 0.66, strata = survival_status)
train <- training(split); train
test <- testing(split); test





rm_TrainControl <- trainControl(method = "CV", 
                                number = 10,
                                summaryFunction = twoClassSummary,
                                classProbs = TRUE,
                                savePredictions = TRUE)

# Define grid of parameters to search over
Values <- seq(2, ncol(df)-1, by = 1)
rf_Grid <- expand.grid(mtry = Values)

set.seed(31)
rf_Model <- train(x = train[, -9], 
                  y = train$survival_status,
                  method = "rf",
                  ntree = 500,
                  tuneGrid = rf_Grid,
                  importance = TRUE,
                  metric = "ROC",
                  trControl = rm_TrainControl)
rf_Model

# Printing best mtry value
cat("Best mtry Value: ", rf_Model$bestTune$mtry, "\n")

# Plotting the parameter profile
plot(rf_Model)

# Test model on test set
rf_Predictions <- predict(rf_Model, newdata = test)

# Print the confusion matrix
rf_ConfusionMatrix <- confusionMatrix(rf_Predictions, test$survival_status)
rf_ConfusionMatrix


############################## Problem 4

gb_TrainControl <- trainControl(method = "CV",
                                summaryFunction = twoClassSummary,
                                classProbs = TRUE,
                                savePredictions = TRUE)

gb_Grid <- expand.grid(interaction.depth = c(1, 3, 5, 7, 9),
                       n.trees = (1:20)*100,
                       shrinkage = c(.01, .1),
                       n.minobsinnode = 3)

set.seed(31)
gbModel <- train(x = train[, -9], 
                 y = train$survival_status,
                 method = "gbm",
                 tuneGrid = gb_Grid,
                 metric = "ROC",
                 verbose = FALSE,
                 trControl = gb_TrainControl)
gbModel

# Best values of n.trees, interaction.depth and shrinkage
print(paste("Best n.trees:", gbModel$bestTune$n.trees))
print(paste("Best interaction.depth:", gbModel$bestTune$interaction.depth))
print(paste("Best shrinkage:", gbModel$bestTune$shrinkage))

# Plot parameter profile
plot(gbModel)

# Test model on test set
gb_Predictions <- predict(gbModel, newdata = test)

# Print the confusion matrix
gb_ConfusionMatrix <- confusionMatrix(gb_Predictions, test$survival_status)
gb_ConfusionMatrix



########



























