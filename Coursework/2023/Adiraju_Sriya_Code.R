
# Extract the data for the relevant time period (5 years)
library(dplyr)
# Read the data from the file

df = read.csv("geoMap.csv", header = F)
df = df[-c(1:2), ]
colnames(df) <- df[1,]
df <- df[-1, ]
head(df)

#Question 1 States Where GG < 1, replace with 0
df[df$`gift for girlfriend: (2/14/13 - 2/14/18)` == '<1', ]
df_filtered <- df[df$`gift for girlfriend: (2/14/13 - 2/14/18)` == "<1", c("Region", "gift for girlfriend: (2/14/13 - 2/14/18)")]

df_selected <- df[, c("Region", "gift for boyfriend: (2/14/13 - 2/14/18)", "gift for girlfriend: (2/14/13 - 2/14/18)")]
df_selected$`gift for girlfriend: (2/14/13 - 2/14/18)` <- ifelse(df_selected$`gift for girlfriend: (2/14/13 - 2/14/18)` == "<1", 0, df_selected$`gift for girlfriend: (2/14/13 - 2/14/18)`)
df_filtered <- df_selected[df_selected$`gift for girlfriend: (2/14/13 - 2/14/18)` == 0, c("Region", "gift for girlfriend: (2/14/13 - 2/14/18)")]
df_filtered
#Question 2 How many states GB>GG ?

df_filtered <- df[, c("Region", "gift for boyfriend: (2/14/13 - 2/14/18)", "gift for girlfriend: (2/14/13 - 2/14/18)")]
df_filtered <- df_filtered[df_filtered$`gift for boyfriend: (2/14/13 - 2/14/18)` > df_filtered$`gift for girlfriend: (2/14/13 - 2/14/18)`, ]
df_filtered
#Question 3 Where GG+10 > GB


df$`gift for boyfriend: (2/14/13 - 2/14/18)` <- as.numeric(df$`gift for boyfriend: (2/14/13 - 2/14/18)`)
df$`gift for girlfriend: (2/14/13 - 2/14/18)` <- as.numeric(df$`gift for girlfriend: (2/14/13 - 2/14/18)`)
class(df$`gift for boyfriend: (2/14/13 - 2/14/18)`)
class(df$`gift for girlfriend: (2/14/13 - 2/14/18)`)

filtered_df <- subset(df, `gift for boyfriend: (2/14/13 - 2/14/18)` < `gift for girlfriend: (2/14/13 - 2/14/18)` + 10, select = c("Region", "gift for boyfriend: (2/14/13 - 2/14/18)", "gift for girlfriend: (2/14/13 - 2/14/18)"))
filtered_df

#WQuestion 4 What is the % of states for which GG+10>GB

percentage <- nrow(filtered_df) / nrow(df) * 100
percentage

#Question 5 New Hampshire GG/GB

nh_df <- df[df$Region == "New Hampshire", ]
nh_df$Ratio <- nh_df$`gift for girlfriend: (2/14/13 - 2/14/18)` / nh_df$`gift for boyfriend: (2/14/13 - 2/14/18)`
nh_df <- nh_df[, c("Region", "Ratio")]
nh_df


#Question 6 Barplot GG & GB


barplot(t(as.matrix(df[,c("gift for boyfriend: (2/14/13 - 2/14/18)", "gift for girlfriend: (2/14/13 - 2/14/18)")])), 
        beside=TRUE, 
        col=c("green","red"), 
        legend.text=c("gift for boyfriend: (2/14/13 - 2/14/18)", "gift for girlfriend: (2/14/13 - 2/14/18)"),
        args.legend=list(x="topleft", bty="n"),
        xlab="Region",
        ylab="Count")

