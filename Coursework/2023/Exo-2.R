library(ggplot2)
library(caret)
#------------------------------------------------------------------------------#

planet <- read.csv("all_exoplanets_2021.csv")
names(planet)
summary(planet)
str(planet)   #Details of each attribute 
colSums(is.na(planet)) #Null Values/Insights about the dataset
planet$Num.Stars <- ifelse(planet$Num.Stars == 1, "Uni", "Multi")

table(planet$Num.Stars)
head(planet)
ggplot(planet, aes(x = Num.Stars)) +
  geom_bar(fill = "lightblue") +
  scale_fill_gradient(low = "white", high = "blue") +
  labs(x = "Number of Stars", y = "Count")


#We can observe that it is a highly inbalanced dataset, so we do some oversampling 
#We can deal with imbalanced datasets using emsemble methods and random forests and SVM's

#--------------------------------Preprocessing the Dataset-----------------------------------------#
nrow(planet)
#We drop The insolation Flux Column since it is just NULL Values 
planet <- subset(planet, select = -c(Insolation.Flux))
names(planet)
#We drop The Equilibrium.Temperature Column since it is mostly just NULL Values
planet <- subset(planet, select = -c(Equilibrium.Temperature))
names(planet)
colSums(is.na(planet)) #Null Values/Insights about the dataset

planet <- subset(planet, select = -c(Stellar.Metallicity.Ratio))
names(planet)


planet_trial1 <- planet[complete.cases(planet[c("Eccentricity", "Mass")]), ]
str(planet_trial1)
colSums(is.na(planet_trial1)) 

nrow(planet_trial1)
planet_trial1$Orbit.Semi.Major.Axis <- ifelse(is.na(planet_trial1$Orbit.Semi.Major.Axis), median(planet_trial1$Orbit.Semi.Major.Axis, na.rm = TRUE), planet_trial1$Orbit.Semi.Major.Axis)
planet_trial1$Stellar.Effective.Temperature <- ifelse(is.na(planet_trial1$Stellar.Effective.Temperature), median(planet_trial1$Stellar.Effective.Temperature, na.rm = TRUE), planet_trial1$Stellar.Effective.Temperature)
planet_trial1$Stellar.Radius <- ifelse(is.na(planet_trial1$Stellar.Radius), median(planet_trial1$Stellar.Radius, na.rm = TRUE), planet_trial1$Stellar.Radius)
planet_trial1$Stellar.Metallicity <- ifelse(is.na(planet_trial1$Stellar.Metallicity), median(planet_trial1$Stellar.Metallicity, na.rm = TRUE), planet_trial1$Stellar.Metallicity)
planet_trial1$Stellar.Surface.Gravity <- ifelse(is.na(planet_trial1$Stellar.Surface.Gravity), median(planet_trial1$Stellar.Surface.Gravity, na.rm = TRUE), planet_trial1$Stellar.Surface.Gravity)
planet_trial1$Distance <- ifelse(is.na(planet_trial1$Distance), median(planet_trial1$Distance, na.rm = TRUE), planet_trial1$Distance)
planet_trial1$Gaia.Magnitude <- ifelse(is.na(planet_trial1$Gaia.Magnitude), median(planet_trial1$Gaia.Magnitude, na.rm = TRUE), planet_trial1$Gaia.Magnitude)
planet_trial1$Stellar.Mass <- ifelse(is.na(planet_trial1$Stellar.Mass), median(planet_trial1$Stellar.Mass, na.rm = TRUE), planet_trial1$Stellar.Mass)
planet_trial1$Orbital.Period.Days <- ifelse(is.na(planet_trial1$Orbital.Period.Days), median(planet_trial1$Orbital.Period.Days, na.rm = TRUE), planet_trial1$Orbital.Period.Days)
colSums(is.na(planet_trial1)) 

ggplot(planet_trial1, aes(x = Num.Stars)) +
  geom_bar(fill = "lightblue") +
  scale_fill_gradient(low = "white", high = "blue") +
  labs(x = "Number of Stars", y = "Count")

#Oversampling the mintoriy class to get a more balanced dataset 
# Count the number of samples in each class
uni_count <- sum(planet_trial1$Num.Stars == "Uni")
multi_count <- sum(planet_trial1$Num.Stars == "Multi")

# If the majority class is "Uni" and minority is "Multi"
if (uni_count > multi_count) {
  # Get the indices of the minority class
  multi_indices <- which(planet_trial1$Num.Stars == "Multi")
  
  # Sample with replacement from the minority class to match the majority class size
  oversampled_indices <- sample(multi_indices, size = uni_count - multi_count, replace = TRUE)
  
  # Duplicate the selected samples and add them to the original data frame
  oversampled_data <- planet_trial1[oversampled_indices,]
  planet_trial1 <- rbind(planet_trial1, oversampled_data)
}


table(planet_trial1$Num.Stars)
ggplot(planet_trial1, aes(x = Num.Stars)) +
  geom_bar(fill = "lightblue") +
  scale_fill_gradient(low = "white", high = "blue") +
  labs(x = "Number of Stars", y = "Count")
str(planet_trial)
nrow(planet_trial1)
planet_trial1 <- subset(planet_trial1, select = -c(Spectral.Type))
write.csv2(planet_trial1, "exoplanets_preprocessed1.csv")
