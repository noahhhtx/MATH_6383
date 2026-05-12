setwd("C:/Users/noahh/OneDrive/Documents/MATH_6383/data")
load("top8-1.RData")

plot(x,y)
regression = lm(y~x)
plot(x, regression$residuals)
summary(regression)

plot(x,y^2)
regression_2 = lm(y^2 ~ x)
plot(x, regression_2$residuals)
summary(regression_2)