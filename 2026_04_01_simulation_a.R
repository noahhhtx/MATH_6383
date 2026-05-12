set.seed(1984)

setwd("C:/Users/noahh/OneDrive/Documents/MATH_6383/data")
load("top7.RData")

T_n = median(x) - median(y)
boot = NULL
B = 10000
for(i in 1:B) {
  
  bs_X = sample(x, length(x), replace = TRUE)
  bs_Y = sample(y, length(y), replace = TRUE)
  bs_stat = median(bs_X) - median(bs_Y)
  boot = c(boot, bs_stat)
  
}
se = sd(boot)
T = T_n / se
pnorm(-abs(T)) + (1 - pnorm(abs(T)))
