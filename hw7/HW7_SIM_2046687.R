setwd("~/MATH_6383/hw7")

data = read.csv("WHO_data.csv")

# change the status variable to binary 
data$Status = ifelse(data$Status == "Developed", 1, 0)

# filter only the variables we want to test
data = data[, c("Country", "Year", "Status", "Adult.Mortality", "Alcohol", 
                "percentage.expenditure", "Hepatitis.B", "Measles", 
                "Life.expectancy")]

AU = data[data$Country == "Australia", 2:ncol(data)]
NZ = data[data$Country == "New Zealand", 2:ncol(data)]
