setwd("~/MATH_6383/data")

data = read.csv("NYC_Bike.csv")
data = data[,c("High.Temp...F.", "Low.Temp...F.", "Total")]

linear_full = lm(data$High.Temp...F.+data$Low.Temp...F.~data$Total)
linear_part = lm(data$High.Temp...F.~data$Total)

rss_full = sum(linear_full$residuals^2)
rss_part = sum(linear_part$residuals^2)

T = 210*log(rss_part/rss_full)
