# Noah Harrison 2046687

set.seed(1984)

popu=rnorm(100000)

n = 10
samp = NULL

for(i in 1:100) {
  
  samp = c(samp, mean(sample(popu, n)))

}

mean(samp)
var(samp)

LSAT = c(576, 635, 558, 578, 666, 580, 555, 661, 651, 605, 653, 575, 545, 572, 594)
GPA = c(3.39, 3.30, 2.81, 3.03, 3.44, 3.07, 3.00, 3.43, 3.36, 3.13, 3.12, 2.74, 2.76, 2.88, 3.96)
n = length(LSAT)
index = c(1:n)

corr_samp = NULL
for(i in 1:10000) {
  
  samp_idx = sample(index, n, replace=TRUE)
  samp_LSAT = LSAT[samp_idx]
  samp_GPA = GPA[samp_idx]
  corr_samp = c(corr_samp, cor(samp_LSAT, samp_GPA))
  
}
mean(corr_samp)
sqrt(var(corr_samp))

n = 50
a = 0.05
samp_med = NULL
for(i in 1:10000) {
  
  bern = rbinom(n, 1, 0.5)
  sampl = c(1:n)
  for(j in 1:n) {
    sampl[j] = (bern[j])*(rnorm(1, 0, 1)) + (1-bern[j])*(rnorm(1, 5, 10))
  }
  samp_med = c(samp_med, median(sampl))
  
}
se = sqrt( var(samp_med) )
LB = mean(samp_med) - qnorm(1-a/2) * se
UB = mean(samp_med) + qnorm(1-a/2) * se
print(paste(LB, UB))

LB_percentile = quantile(samp_med, a/2)
UB_percentile = quantile(samp_med, 1-a/2)
print(paste(LB_percentile, UB_percentile))