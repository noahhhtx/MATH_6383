setwd("~/MATH_6383/data")
data = read.csv("crop.data.csv")

aov_fit = aov(yield~fertilizer, data)
summary(aov_fit)

aov_tw_fit = aov(yield~fertilizer*density, data)
summary(aov_tw_fit)
