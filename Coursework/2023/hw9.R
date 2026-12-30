
############Problem3

# Load necessary libraries
library(tidyverse)    # for data manipulation and visualization
library(cluster)     # for clustering algorithms
install.packages("factoextra")
library(factoextra)  # for visualization of clustering results
install.packages("tidyr")
library(tidyr)
# Load the dataset
hw9 <- read.csv("hw9.csv")

# Select relevant columns and standardize the data
task.df <- hw9 %>% select(Carbo, Sugars, Potassium) %>% scale()

# Plot the wss-k graph using the wss method
set.seed(123)
wss <- vector()
for(i in 1:10){
  wss[i] <- kmeans(task.df, centers=i, nstart=10)$tot.withinss
}
plot(1:10, wss, type="b", xlab="Number of clusters", ylab="Within groups sum of squares")

# Plot the silhouette-k graph using the silhouette method
fviz_nbclust(task.df, kmeans, method = "silhouette", nstart=10)

# Run the k-means algorithm with 4 clusters
set.seed(31)
k4 <- kmeans(task.df, centers = 4, nstart = 25)

# Prepare the cluster profile table
cluster_profile <- data.frame(
  Cluster = 1:4,
  Size = table(k4$cluster),
  Carbo = tapply(hw9$Carbo, k4$cluster, mean),
  Sugars = tapply(hw9$Sugars, k4$cluster, mean),
  Potassium = tapply(hw9$Potassium, k4$cluster, mean)
)
cluster_profile



#########
# Load necessary libraries
library(cluster)
library(factoextra)

# Load the dataset
hw9 <- read.csv("hw9.csv")

# Convert columns to factors
hw9$Mfr <- as.factor(hw9$Mfr)
hw9$Type <- as.factor(hw9$Type)
hw9$Protein <- as.factor(hw9$Protein)
hw9$Fiber <- as.factor(hw9$Fiber)

# Calculate the Gower distance
d <- daisy(hw9, metric = "gower")
print(d)

# Run the pam algorithm with k=2 through 10 and store the results
results <- list()
for (k in 2:10) {
  results[[k]] <- pam(d, k = k)
}
print(results)
# Plot silhouette-k graph
sil <- sapply(results, function(x) mean(silhouette(x)$width))
plot(2:10, sil, type = "b", xlab = "Number of clusters (k)", ylab = "Silhouette Width")

# Find optimal k
optimal_k <- which.max(sil)
cat("The optimal number of clusters is", optimal_k, "\n")


sil_width <- c(NA)
for(i in 2:10){
  pam_k <- pam(d, diss = TRUE, k = i)
  sil_width[i] <- pam_k$silinfo$width
}

best_k <- which.max(sil_width)
best_k

# Plot sihouette width (higher is better)
plot(1:10, sil_width, xlab = "Number of clusters",
     ylab = "Silhouette Width")
lines(1:10, sil_width)

############################

# Load necessary libraries
library(cluster)
library(factoextra)

# Load the dataset
hw9 <- read.csv("hw9.csv")

# Convert columns to factors
hw9$Mfr <- as.factor(hw9$Mfr)
hw9$Type <- as.factor(hw9$Type)
hw9$Protein <- as.factor(hw9$Protein)
hw9$Fiber <- as.factor(hw9$Fiber)

# Calculate the Gower distance
d <- daisy(hw9, metric = "gower")

# Run the agnes algorithm with average, single, complete, and ward methods
ag <- list()
methods <- c("average", "single", "complete", "ward")
for (i in 1:length(methods)) {
  ag[[i]] <- agnes(d, method = methods[i])
}

# Collect agglomerative coefficients and plot a bar graph of the coefficients
coefficients <- sapply(ag, function(x) x$ac)
barplot(coefficients, main = "Agglomerative Coefficients", xlab = "Method", ylab = "Coefficient", names.arg = methods)

# Run the agnes algorithm once more with the best method (ward.D2)
best_ag <- ag[[4]]

# Cut the tree with k = 4
cut <- cutree(best_ag, k = 4)

# Show the row numbers for each cluster, which shows cluster membership
cluster_membership <- data.frame(row = rownames(hw9), cluster = cut)
print(cluster_membership)












