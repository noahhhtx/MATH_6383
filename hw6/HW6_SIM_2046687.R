set.seed(6383)

var_plugin <- function(X) {
  return( var(X) * ( (length(X)-1) / length(X) ) )
}

stop <- function(){
  readline(prompt="Press ENTER to continue.\n")
}

CAT = c(11, 12, 7, 16, 9, 11, 7, 10, 9, 8, 9, 7, 16, 7, 9, 8, 13, 10, 11, 9, 13, 13, 10, 10, 10, 7, 7, 6, 7, 8, 12, 13, 9, 6, 9, 11, 10, 8, 12, 10, 9, 10, 8, 14, 13, 13, 10, 12)
DOG = c(8, 8, 16, 16, 9, 13, 14, 13, 10, 12, 10, 6, 14, 8, 13, 14, 7, 13, 7, 8, 4, 11, 7, 12, 8, 5, 12, 8, 10, 12, 12, 6, 10, 15, 11, 12, 3, 8, 11, 10, 10, 8, 12)

var_plugin(DOG)
var_plugin(CAT)

# Computing p-value based on Wald-esque approximation

c_norm = qnorm(1-0.05)
T_n = var_plugin(DOG) - var_plugin(CAT)
T_n

B = 10000
boot = NULL
for(i in 1:B) {
  
  DOG_boot = sample(DOG, length(DOG), replace = TRUE)
  CAT_boot = sample(CAT, length(CAT), replace = TRUE)
  boot_stat = var_plugin(DOG_boot) - var_plugin(CAT_boot)
  boot = c(boot, boot_stat)
  
}

hist(boot, xlim = c(-5, 16), main = expression(paste("Bootstrap Estimates of ", delta)), xlab = expression(hat(delta)))
stop()

se = sqrt( var_plugin(boot)  )
se

T = T_n / se
T

X_norm = seq(-3, 3, , 500)
plot(X_norm, dnorm(X_norm), type='l', main = "Test Using Normal Approximation", xlab="X", ylab="f(X)")
abline(v = c_norm, col='red')
abline(v = T, col='blue')
legend("topright", c("Critical Value", "Test Statistic"), fill = c("red", "blue"))
stop()

p_norm = 1 - pnorm(T)
p_norm

qqnorm(CAT, main = "Normal Q-Q Plot for Cat Island Sample")
qqline(CAT,col='red')
stop()

qqnorm(DOG, main = "Normal Q-Q Plot for Dog Island Sample")
qqline(DOG,col='red')
stop()

# F-Test

T_F = var(DOG) / var(CAT)
n = length(DOG)
m = length(CAT)

X_f = seq(0, 3, , 500)
c_f = qf(1-0.05, n-1, m-1)
plot(X_f, df(X_f, n-1, m-1), type='l', main = "F-Test", xlab="X", ylab="f(X)")
abline(v = c_f, col='red')
abline(v = T_F, col='blue')
legend("topright", c("Critical Value", "Test Statistic"), fill = c("red", "blue"))
stop()

p_f = 1 - pf(T_F, n-1, m-1)
p_f
