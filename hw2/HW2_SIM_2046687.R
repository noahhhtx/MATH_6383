# Noah Harrison 2046687

set.seed(67)
a = 1
b = 1

# 1. Poisson Simulation
Y_vector = NULL
for(i in 1:1000) {
  X = rgamma(1, shape = a, scale = b)
  Y = rpois(1, X)
  Y_vector = c(Y_vector, Y)
}
mean_Y = mean(Y_vector)
var_Y = var(Y_vector)

par(mfrow = c(1, 2))
plot(density(Y_vector), main = "Simulated Density of Y", xlab = "Value")
hist(Y_vector, main="Simulated Distribution of Y", xlab = "Value")
readline(prompt="Press ENTER to continue.\n")

# 2. Negative Binomial
p = mean_Y / var_Y
r = p * mean_Y / (1 - p)

NBinom_vector = NULL
for(i in 1:1000){
  NBinom_vector = c(NBinom_vector, rnbinom(1, size=r, prob=p))
}
dvals = dnbinom(sort(Y_vector), size=r, prob=p)

par(mfrow = c(1,1))
plot(density(Y_vector), main = "Y vs. Negative Binomial", xlab = "Value")
lines(density(NBinom_vector), col="red")
lines(sort(Y_vector), dvals, col="blue")
legend("topright", c("Y Distribution", "NB Distribution from Simulation", "NB Distribution using dnbinom"), fill = c("black", "red", "blue") )
readline(prompt="Press ENTER to continue.\n")