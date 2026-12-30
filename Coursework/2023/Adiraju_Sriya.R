# Analyze MLD GS Language Detection

# clear ing workspace and console
rm(list=ls())
cat("\014")
graphics.off() 

# loading required libraries
library("cld2")
library("cld3")
library("readr")
library("magrittr")

# reset the working directory for the project without hard-coding
setwd(here::here())
getwd()
# loading the file names that need to be processed into "files.txt"
files.txt <- list.files("Data/Sentence Data")
files.txt

#################### LANGUAGE DETECTION TOOL: CLD2 ####################
# setting the path to access the files within the Data folder within the project
setwd("./Data/sentence data/")

Result.DF <- data.frame()
for (ff in 1:length(files.txt)) { 
  fn <- files.txt[ff]
  txt.data <- read_tsv(fn)
  # getting language code
  Lg.Data.Code <- cld2::detect_language(txt.data[[1]]) 
  # getting language 
  Lg.Data.Lg <- cld2::detect_language(txt.data[[1]], lang_code = FALSE) 
  # removing NAs from language code and language
  Lg.Data.Code <- Lg.Data.Code[!is.na(Lg.Data.Code)]; Lg.Data.Lg <- Lg.Data.Lg[!is.na(Lg.Data.Lg)]  
  
  # finding dominant language and language code
  Predicted.Lg.Code <- names(sort(table(Lg.Data.Code), decreasing=TRUE)[1])  
  Predicted.Lg <- names(sort(table(Lg.Data.Lg), decreasing=TRUE)[1])
  
  # extracting the language 2 letter code from the file name (i.e. get "ar" from "sentence_ar.txt")
  GT.Lg <- gsub("sentence_(.*?)\\.txt", "\\1", files.txt) 
  Correct <- GT.Lg == Predicted.Lg.Code
  
  temp1 <- data.frame(GS_Lg_Code=GT.Lg, Pred_Lg_Code=Predicted.Lg.Code, Correct=Correct, Pred_Lg=Predicted.Lg, stringsAsFactors = FALSE)
  Result.DF <- rbind(Result.DF, temp1)
}

# result of language detection
knitr::kable(Result.DF) 
# result of correct predictions using Language Detection Tool
subset(Result.DF, Correct == TRUE) 


#################### LANGUAGE DETECTION TOOL: CLD3 ####################
Result.DF <- data.frame()
for (ff in 1:length(files.txt)) { 
  fn <- files.txt[ff]
  txt.data <- read_tsv(fn)
  Lg.Data.Code <- cld3::detect_language(txt.data[[1]]) 
  Lg.Data.Lg <- cld3::detect_language(txt.data[[1]]) 
  Lg.Data.Code <- Lg.Data.Code[!is.na(Lg.Data.Code)]; Lg.Data.Lg <- Lg.Data.Lg[!is.na(Lg.Data.Lg)] 
  
  Predicted.Lg.Code <- names(sort(table(Lg.Data.Code), decreasing=TRUE)[1]) 
  Predicted.Lg <- names(sort(table(Lg.Data.Lg), decreasing=TRUE)[1])  
  
  GT.Lg <- gsub("sentence_(.*?)\\.txt", "\\1", files.txt)  
  Correct <- GT.Lg == Predicted.Lg.Code
  
  temp1 <- data.frame(GS_Lg_Code=GT.Lg, Pred_Lg_Code=Predicted.Lg.Code, Correct=Correct, Pred_Lg=Predicted.Lg, stringsAsFactors = FALSE)
  Result.DF <- rbind(Result.DF, temp1)
}

knitr::kable(Result.DF) 
subset(Result.DF, Correct == TRUE) 
