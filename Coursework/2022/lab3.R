scores <- c(66,74,64,63,65,62,84,67,86,77)
order(scores)
sort(scores)



athlete.info <- data.frame( 
  Name = c("Mayweather", "Ronaldo", "James", "Messi", "Bryant"), 
  Salary = c(105, 52, 19.3, 41.7, 30.5),
  Endorsements = c(0, 28, 53, 23, 31), 
  Sport = c("Boxing", "Soccer", "Basketball", "Soccer", "Basketball")) 

athlete.info[c("Name", "Sport", "Salary", "Endorsements")] -> athlete.info
athlete.info
 
athlete.info[order(-athlete.info$Salary, athlete.info$Sport )] 

subset(athlete.info, order(-athlete.info$Salary) & order(athlete.info$Sport))



