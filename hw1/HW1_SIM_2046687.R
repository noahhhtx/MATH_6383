# Noah Harrison 2046687
# Accompanying code for HW1's simulation question.

set.seed(67)
mu = 0
n = 10
Xbar = -0.9
s = 1.1
sigma = 1
alpha_vals = c(0.05, 0.01)

T_stat = Xbar * sqrt(n) / s

no_sim = 1000

sim1 = NULL

# Simulating test statistics when the Null Hypothesis is true

for(i in 1:no_sim){
  
  sample = rnorm(n, mu, sigma)
  # T = Xbar * sqrt(n) / s
  T = ( sum(sample)/n ) * sqrt(n) / sd(sample)
  sim1 = c(sim1, T)
  
}

plot(density(sim1))
y = dt(sort(sim1), n-1)
lines(sort(sim1), y, col="red")
abline(v = T_stat, col="blue")

readline(prompt="Press ENTER to continue.\n")

# Creating power curves

for(a in alpha_vals){
  
  c = quantile(sim1, 1-a/2)
  mus = seq(-2, 2, , 100)
  power = NULL
  for(p in mus){
    
    sim2 = NULL
    for(j in 1:no_sim) {
      
      sample = rt(n, n-1, (p / (sigma / sqrt(n))))
      T = ( ( sum(sample) / n - p ) / ( sd(sample) / sqrt(n) ) )
      sim2 = c(sim2, T) 
      
    }
    
    power = c(power, length(sim2[abs(sim2) > c])/no_sim)
    
  }
  
  plot(mus, power, type="l")
  title(paste("Alpha Value of", a))
  print(min(power))
  
  readline(prompt="Press ENTER to continue.\n")
  
}

# Computing p-value

pvalue = length(sim1[abs(sim1) > abs(T_stat)])/length(sim1) 
print(pvalue)