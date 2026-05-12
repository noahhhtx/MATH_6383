set.seed(67)
m = 2
n = 100
sigma = matrix( c(1, 0.1, 0.1, 1), nrow = 2, ncol = 2 )
s = sum(sigma)
mu = matrix(0, m, 1)

library(MASS)

sim1 = NULL

# simulate Xbar

for(i in 1:1000){
  
  sample1 = mvrnorm(n, mu, sigma)
  T = sum(colSums((sample1))/n)
  sim1 = c(sim1, T)
  
}

plot(density(sim1))

y = dnorm(sort(sim1), 0, sqrt(s/n))
lines(sort(sim1), y, col=2)

alpha = 0.05
c = quantile(sim1, 1-alpha)

mu1 = seq(0, 2, , 100)

power = NULL

for(i in 1:100){
  
  sim2 = NULL
  
  for(j in 1:1000){
    
    sample2 = mvrnorm(n, rep((mu1[i]), m), sigma)
    T = sum(colSums((sample2))/n)
    sim2 = c(sim2, T)
    
  }
  
  temp = sim2[sim2>c]
  power = c(power, length(temp)/1000)
  
}

plot(mu1, power, type="l")

data = mvrnorm(n, rep(0.1, m), sigma)
T = sum(colSums(data)/n)
pvalue = length(sim1[sim1>T])/length(sim1)