setwd("~/MATH_6383/data")

data = read.table("may4.txt", header=TRUE)

Xbar = colMeans(data)
Xbar = matrix(Xbar,4,1)
data_transpose = t(data)
sigma_MLE = matrix(0, nrow(Xbar), nrow(Xbar))
for(i in 1:ncol(data_transpose)){
  sigma_MLE = sigma_MLE + ( (data_transpose[,i]-Xbar)%*%t(data_transpose[,i]-Xbar) )
}
sigma_MLE = sigma_MLE / ncol(data_transpose)
S = (n/(n-1)) * sigma_MLE
n = ncol(data_transpose)
p = nrow(Xbar)
mu_0 = matrix(c(138,130,33,145),4,1)
S_1 = solve(S)
T2 = n*(t(Xbar - mu_0)%*%S_1%*%(Xbar-mu_0))
T2 = T2[1,1]
T = T2*(n-p)/(p*(n-1))
pval = 1-pf(T,p,n-p)
