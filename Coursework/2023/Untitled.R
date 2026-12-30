#Recursive Feature Elimination with Cross-Validation (RFECV)
# Split the data into training and testing sets
set.seed(123) # for reproducibility
planet_trial$Num.Stars <- as.factor(planet_trial$Num.Stars)
trainIndex <- createDataPartition(planet_trial$Num.Stars, p = .66, list = FALSE)
trainData <- planet_trial[trainIndex, ]
testData <- planet_trial[-trainIndex, ]

# Define the control parameters for RFECV
control <- rfeControl(
  functions = caretFuncs, # use default functions
  method = "cv", # use cross-validation
  number = 10, # number of folds for cross-validation
  verbose = FALSE # suppress output
)

# Define the model and features to be used in RFECV
model <- train(Num.Stars ~ ., data = trainData, method = "svmRadial")
features <- c("Num.Planets","Orbital.Period.Days","Orbit.Semi.Major.Axis" ,
              
              "Mass"            ,              "Eccentricity" ,              
              "Stellar.Effective.Temperature" ,"Stellar.Radius"      ,         
              "Stellar.Mass"     ,  "Stellar.Surface.Gravity"      ,
              "Distance"            ,          "Gaia.Magnitude" ) 

# Perform RFECV
rfe_results <- rfe(
  x = trainData[, features],
  y = trainData$Num.Stars,
  sizes = c(1:17), # range of feature subset sizes to consider
  rfeControl = control,
  method = "svmRadial"
)

# Print the results
print(rfe_results)

# Plot the results
plot(rfe_results, type=c("g", "o"))



