data <- c(80, 75, 85, 82, 90, 88, 92, 95, 91, 98, 84, 87) 
sales <- matrix(data, nrow = 3, ncol = 4, byrow = TRUE) 

sales

c(max(sales[1,]), max(sales[2,]), max(sales[3,]))

c(which.max(sales[1,]), which.max(sales[2,]), which.max(sales[3,]))
# "Store 1 had max sales of 85 in Quarter 3" 
#"Store 2 had max sales of 95 in Quarter 4" 
#"Store 3 had max sales of 98 in Quarter 2"

paste("Store", 1:3, "had max sales of",c(max(sales[1,]), max(sales[2,]), max(sales[3,])), "in Quater",c(which.max(sales[1,]), which.max(sales[2,]), which.max(sales[3,])) )           

paste("Store", 1:nrow(sales), "had max sales of", apply(sales,1,max), "in Quater",apply(sales, 1, which.max))                                       
      
apply(sales, 2, max)
apply(sales, 2, which.max)

paste("Store", apply(sales, 2, which.max), "had max sales of", apply(sales, 2, max), "in Quater", 1:ncol(sales))
