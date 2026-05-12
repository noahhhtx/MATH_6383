setwd("~/MATH_6383/data")
set.seed(67)

data = read.table("hw9.txt")
N = (nrow(data)*ncol(data))
data = t(as.matrix(data))
k = ncol(data)

stop <- function(){
  readline(prompt="Press ENTER to continue.\n")
}

likelihood = function(data, mu, sigma) {
  
  n = (nrow(data)*ncol(data))
  mu_matrix = t(matrix(mu, ncol(data), nrow(data)))
  squared_diff = (data - mu_matrix)^2
  e = exp( -(1/(2*(sigma^2))) * sum(squared_diff) )
  return( e / ( (sigma^n) * ( (2*pi)^(n/2) ) ) )
  
}

# part 1: testing equality of means

# under H1... (also the general case)
means_h1 = colMeans(data)
mean_matrix = t(matrix(means_h1, 4, 10))
squared_diff_h1 = (data - mean_matrix)^2
sigma_h1 = sum(squared_diff_h1) / N
L_1 = likelihood(data, means_h1, sqrt(sigma_h1))

# under H0...
mean_h0 = sum(data) / N
mean_vector_h0 = matrix(mean_h0, 1, 4)
mean_matrix_h0 = t(matrix(mean_h0, 4, 10))
squared_diff_h0 = (data - mean_matrix_h0)^2
sigma_h0 = sum(squared_diff_h0) / N
L_0 = likelihood(data, mean_vector_h0, sqrt(sigma_h0))

likelihood_ratio = L_0 / L_1
T_1 = -2*log(likelihood_ratio)

likelihood_ratio_analytic = (sqrt(sigma_h1)^N)/(sqrt(sigma_h0)^N)
T_1_analytic = -2*log(likelihood_ratio_analytic)

# since ANOVA can be viewed as a regression problem, we can also try that.
newdata = data.frame(matrix(data, nrow(data)*ncol(data), 1))
names(newdata) = c("Y")
newdata$null = 1
newdata$null = as.factor(newdata$null)
newdata$alt = ceiling(c(1:40)/10)
newdata$alt = as.factor(newdata$alt)
dummy_null = matrix(0, nrow(newdata), k)
dummy_null[,1] = 1
dummy_alt = matrix(0, nrow(newdata), k)
dummy_alt[c(1:10),1] = 1
dummy_alt[11:20,2] = 1
dummy_alt[21:30,3] = 1
dummy_alt[31:40,4] = 1
linear_null = lm(newdata$Y~dummy_null)
rss_null = sum(linear_null$residuals^2)
linear_alt = lm(newdata$Y~dummy_alt)
rss_alt = sum(linear_alt$residuals^2)
T_1_linear = N*log(rss_null/rss_alt)

T_1
T_1_analytic
T_1_linear
stop()

df_1 = (k+1)-2
X = seq(0,13,,100)
critical_1 = qchisq(0.95, 3)
plot(X, dchisq(X, df_1), type='l', xlab="X", ylab="f(X)", 
     main = "Chi-Square Distribution, df = 3")
abline(v=critical_1, col='red')
abline(v=T_1, col='blue')
legend("topright", c("Critical Region", "Test Statistic"),
       fill=c('red','blue'))
pval_1 = 1-pchisq(T_1, 3)
pval_1
stop()

# part 2: testing sigma

crit = qchisq(0.95, 1)
n_sim = 250
possible_sigma = seq(0.01,4,,250)
power = NULL
for(s in possible_sigma){
  
  temp_vec = NULL
  
  for(i in 1:n_sim){
    
    temp_dat = matrix(rnorm(N, 1, s), nrow(data), ncol(data))
    sigma_MLE = sum((temp_dat-1)^2)/N
    lr_h0 = likelihood(temp_dat, matrix(1,1,ncol(data)), 1)
    lr_h1 = likelihood(temp_dat, matrix(1,1,ncol(data)), sqrt(sigma_MLE))
    lr = lr_h0/lr_h1
    lambda = -2*log(lr)
    temp_vec = c(temp_vec, lambda)
    
  }
  
  power_val = length(temp_vec[temp_vec>crit])/n_sim
  power = c(power, power_val)
  
}

plot(possible_sigma, power, xlab=expression(sigma), 
     ylab=expression(paste(beta,"(",sigma,")")),
     type='l', main="Simulated Power Curve")
stop()

 sigma_2 = sum((data-1)^2)/N

power = function(sigma_0, sigma_1, N, d){
  
  return( 1-pchisq( ((sigma_0*N*d)/sigma_1), N-1 ) )
  
}

power_2 = function(sigma_0, sigma_1, N, d){
  
  return( pchisq( ((sigma_0*N*d)/sigma_1), N-1) )
  
}

d = qchisq(0.95,N-1)/N
X_power = seq(0.01,3.5,,100)
plot(X_power, power(1, X_power, N, d), type='l', xlab=expression(sigma),
     ylab=expression(paste(beta,"(",sigma,")")), 
     main=expression(paste("Power Curve for ",sigma)))
abline(h=0.05)
abline(v=1)
stop()

X_power_2 = seq(0.01,2,,100)
d_2 = qchisq(0.05,N-1)/N
plot(X_power_2, power_2(1, X_power_2, N, d_2), type='l', xlab=expression(sigma),
     ylab=expression(paste(beta,"(",sigma,")")), 
     main=expression(paste("Power Curve for ",sigma)))
abline(h=0.05)
abline(v=1)
stop()

T_2 = (N*sigma_2)/1
pval_sigma = pchisq(T_2, N-1)
pval_sigma
stop()