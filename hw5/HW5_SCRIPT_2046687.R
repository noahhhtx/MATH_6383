# Noah Harrison 2046687
# Accompanying script for HW5.

stop <- function(){
  readline(prompt="Press ENTER to continue.\n")
}

set.seed(6383)

a = 75
b = 1/5

x=seq(7,23,,1000)
y = dgamma(x, shape=a, scale=b)
plot(x,y,type='l', xlab="Age (Years)", ylab ="Probability of Surviving Until Age", main="Distribution of Scottish Fold's Lifespan")
stop()

n = 20
popu = rgamma(n, shape=a, scale=b)
popu

hist(popu, main = "Sample of Cat Lifespans", xlab = "Age (Years)")
stop()

# we're interested in finding the probability that a Scottish Fold will live longer than 17 years.
true_prob = 1-pgamma(16,shape=a,scale=b)
true_prob
T_n = length(popu[popu>16]) / n
T_n

niter = 10000
probs = NULL
for(i in 1:niter) {
  
  samp = sample(popu, n, TRUE)
  prop = length(samp[samp>16]) / n
  probs = c(probs, prop)
  
}

hist(probs, main="Bootstrap Estimates of P(X>16)", xlab="P*(X>16)")
stop()

se = sqrt(var(probs))
se

alpha = 0.05

# 1) 95% confidence interval based on percentiles
CI_percentile = c(quantile(probs, alpha/2), quantile(probs, 1-alpha/2))
CI_percentile

# 2) 95% bootstrap pivotal confidence interval based 
CI_pivotal = c(2*T_n - quantile(probs,1-alpha/2), 2*T_n - quantile(probs, alpha/2))
CI_pivotal

# 3) 95% confidence interval based on normal approximation
CI_normal = c(T_n - se*qnorm(1-alpha/2), T_n + se*qnorm(1-alpha/2))
CI_normal

LB = min(c(CI_percentile[1], CI_pivotal[1], CI_normal[1]))
UB = max(c(CI_percentile[2], CI_pivotal[2], CI_normal[2]))

plot(segments(x0=0,x1=0,y0=0,y1=0), xlim = c(LB, UB), ylim=c(0.5, 3.5), xlab="Value", ylab="", yaxt="n", main = "95% Confidence Intervals for P*(X>16)")
axis(2, tck=0, at = c(1,2,3), labels = c("Normal","Pivotal","Percentile"))
lines(segments(x0 = CI_percentile[1], x1 = CI_percentile[2], y0 = 3, lwd=50, col='red', lend='butt'))
lines(segments(x0 = CI_pivotal[1], x1 = CI_pivotal[2], y0 = 2, lwd=50, col='red', lend='butt'))
lines(segments(x0 = CI_normal[1], x1 = CI_normal[2], y0 = 1, lwd=50, col='red', lend='butt'))