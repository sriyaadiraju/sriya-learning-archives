

                              #Question 2

library(forecast)
library(ggplot2)
library(cowplot)
library(dplyr)
library(ggplot2)
library(Metrics)
install.packages("Metrics")
steel <- read.csv("hw10_steel.csv")
head(steel)
names(steel)
#1 Time plot

date <- as.Date(steel$Date, format = "%m/%d/%Y")

# extract the year from the date object
year <- format(date, "%Y")

plot(steel$Steel.Shipments, type = "l", xlab = "Time", ylab = "Steel Shipments",
     main = "Time Plot")

## frequency: number of times data was collected per year
steel.ts <- ts(steel$Steel.Shipments, start = c(1984,1),
                   end = c(1991,3), freq = 12)
plot(steel.ts, xlab = "Time", ylab = "Shipments", main = "Steel (")

max(year)

#Seasonal boxplot 
boxplot(steel$Steel.Shipments ~ year, data = steel.ts, xlab = "Year", ylab = "Steel Shipment", main = "Seasonal Boxplot")
help(boxplot)

#Split Time Series 


range(steel$Steel.Shipments.)


library(dplyr)

# Load the time series data into a dataframe


# Convert the "Date" column to a date format
steel$Date <- as.Date(steel$Date)

# Sort the dataframe in ascending order based on the "Date" column
df <- arrange(steel, Date)

# Create a boolean mask for the rows that fall within the training period
train_mask <- df$Date >= as.Date('1984-01-01') & df$Date <= as.Date('1989-12-31')

# Split the dataframe into training and validation sets based on the boolean mask
train_df <- filter(df, train_mask)
val_df <- filter(df, !train_mask)

# Build a linear trend model from the training set
model <- lm(Steel.Shipments ~ Date, data = train_df)

# Make predictions on the validation set
val_df$pred <- predict(model, newdata = val_df)
head(val_df)
# Plot actual vs. predicted graph
ggplot(val_df, aes(x = Date)) +
  geom_line(aes(y = Steel.Shipments, color = "Actual")) +
  geom_line(aes(y = pred, color = "Predicted")) +
  labs(title = "Actual vs. Predicted Steel Shipments", x = "Date", y = "Shipments", color = "blue") +
  scale_color_manual(values = c("Actual" = "black", "Predicted" = "red"))

# Calculate RMSE
rmse <- rmse(val_df$Steel.Shipments, val_df$pred)
cat("RMSE: ", rmse)
###############################


model <- nls(Steel.Shipments ~ a * exp(b*Date), data = train_df, start = list(a = 1, b = 0.01))

# Make predictions on the validation set
val_df$pred <- predict(model, newdata = val_df)

# Plot actual vs. predicted graph
ggplot(val_df, aes(x = Date)) +
  geom_line(aes(y = Steel.Shipments, color = "Actual")) +
  geom_line(aes(y = pred, color = "Predicted")) +
  labs(title = "Actual vs. Predicted Steel Shipments", x = "Date", y = "Shipments", color = "") +
  scale_color_manual(values = c("Actual" = "black", "Predicted" = "red"))

# Calculate RMSE
rmse <- rmse(val_df$Steel.Shipments, val_df$pred)
cat("RMSE: ", rmse)


# Build an exponential trend model from the training set
model <- nls(Steel.Shipments ~ a * exp(b * as.numeric(Date - min(Date))), data = train_df, start = list(a = 1, b = 0.01))

# Convert the date column to a date format
df$Date <- as.Date(df$Date, format = "%m/%d/%Y")

# Extract the year from the date column
df$Year <- as.numeric(format(df$Date, "%Y"))


# Fit a polynomial trend model to the training set
model <- lm(Steel.Shipments ~ poly(Date, 3, raw=TRUE), data=train_df)

# Make predictions on the validation set
pred <- predict(model, newdata=valid)

# Plot actual vs. predicted values
ggplot(data=valid, aes(x=Date, y=Steel.Shipments)) +
  geom_line(color="blue", size=1) +
  geom_line(aes(y=pred), color="red", size=1) +
  xlab("Date") +
  ylab("Steel Shipments") +
  ggtitle("Actual vs. Predicted Steel Shipments") +
  theme_bw()

# Calculate RMSE
rmse <- RMSE(pred, valid$Steel.Shipments)
cat("RMSE:", rmse)

####################################

#load the dataset
data <- read.csv("hw10_air-2.csv", header = TRUE)
head(data)
tail(data)
help(ts)
air.ts <- ts(data$Ozone, start = c(1955,1),
                   end = c(1973,3), freq = 12)
## plot the series
plot(air.ts, xlab = "Time", ylab = "Ozone", ylim = c(1,20),
     bty = "l")
lines(air.ts$fitted, lwd = 2)
#split the time series into training and validation sets
train <- data[1:108, ]
valid <- data[109:nrow(data), ]

#build a model with trend and seasonality
library(forecast)
fit <- ets(air.ts, model = "AAN", damped = TRUE)

#make predictions on the validation set
pred <- forecast(fit, h = nrow(valid))

#plot the actual vs predicted values
plot(valid$Date, valid$Ozone, type = "l", xlab = "Year", ylab = "Ozone", xlim =c(1955,1973))
lines(pred$mean, col = "red")

#calculate RMSE
rmse <- sqrt(mean((pred$mean - valid$Ozone)^2))
cat("RMSE of ETS model:", rmse, "\n")

#build Holt-Winter's triple exponential smoothing model
fit_hw <- HoltWinters(air.ts)

#make predictions on the validation set
pred_hw <- forecast(fit_hw, h = nrow(valid))

#plot the actual vs predicted values
plot(air.ts, type = "l", xlab = "Year", ylab = "Ozone")
lines(pred_hw$mean, col = "red")
data <- na.omit(data)
#calculate RMSE
rmse_hw <- sqrt(mean((pred_hw$mean - valid$Ozone)^2))
cat("RMSE of Holt-Winter's model:", rmse_hw, "\n")

#run auto.arima function to find "best" parameters
fit_arima <- auto.arima(air.ts, seasonal = TRUE, stepwise = FALSE, approximation = FALSE)

#print the best parameters
cat("Best parameters:", fit_arima$arma[1], fit_arima$arma[2], fit_arima$arma[3], "\n")

#build an arima model using the best parameters
fit_arima <- Arima(train$Passengers, order = c(fit_arima$arma[1], 1, fit_arima$arma[2]), seasonal = list(order = c(fit_arima$arma[3], 1, 0)))

#make predictions on the validation set
pred_arima <- forecast(fit_arima, h = nrow(valid))

#plot the actual vs predicted values
plot(air.ts, type = "l", xlab = "Year", ylab = "Ozone")
lines(pred_arima$mean, col = "green")

#calculate RMSE
rmse_arima <- sqrt(mean((pred_arima$mean - valid$Ozone)^2))
cat("RMSE of ARIMA model:", rmse_arima, "\n")

###########################################






















