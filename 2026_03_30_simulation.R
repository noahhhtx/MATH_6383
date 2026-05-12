# Noah Harrison 2046687

set.seed(20030331)

n = 150

lambda = c(1, 0.2)
bern = rbinom(n, 1, 0.7)
samp = NULL
for(i in 1:n){
  samp = c(samp, (bern[i])*(rexp(1,rate=lambda[1])) + (1-bern[i])*(rexp(1,rate=lambda[2])) )
}

samp_mean = mean(samp)

niter = 1000
boot = NULL
for(i in 1:niter){

  bs = sample(samp, n, replace=TRUE)
  sm = mean(bs)
  boot = c(boot, sm)
    
}
hist(boot)
se = sqrt(var(boot))
se
alpha = 0.05
CI = c(quantile(boot, alpha/2), quantile(boot,1-alpha/2))
CI

se_general = sqrt( var(samp) / n )
se_general
