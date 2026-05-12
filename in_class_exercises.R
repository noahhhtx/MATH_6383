setwd("~/MATH_6383/data")

NYC_data = read.csv("NYC_Bike.csv")
NYC_data = NYC_data[,c("Total","High.Temp...F.","Low.Temp...F.")]
NYC_data$X_new = NYC_data$High.Temp...F. + NYC_data$Low.Temp...F.
restricted_model = lm(Total~X_new, data=NYC_data)
full_model = lm(Total~High.Temp...F.+Low.Temp...F., data=NYC_data)
RSS_restrict = sum(restricted_model$residuals^2)
RSS_full = sum(full_model$residuals^2)
n = nrow(NYC_data)
T_lm = n*log(RSS_restrict/RSS_full)
pval_lm = 1-pchisq(T_lm, 1)

data = read.table("final_review1.txt", header=TRUE)
data$y = ifelse(data$y>0,1,0)
logistic_restricted = glm(data$y~data$x2+data$x3, family='binomial')
logistic_full = glm(data$y~data$x1+data$x2+data$x3, family='binomial')
T_log = 2*(logLik(logistic_full)-logLik(logistic_restricted))
pval_log = 1-pchisq(T_log,1)
