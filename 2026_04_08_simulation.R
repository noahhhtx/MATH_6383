setwd("C:/Users/noahh/OneDrive/Documents/MATH_6383/data")
data = read.csv("crime_data.csv")

multiple_reg = lm(R ~ Age + S + Ed + Ex0 + Ex1 + LF + M + N + NW + U1 + U2 + 
                    W + X, 
                  data = data)
summary(multiple_reg)
plot(multiple_reg)
