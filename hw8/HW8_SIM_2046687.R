stop <- function(){
  readline(prompt="Press ENTER to continue.\n")
}

X = seq(5,10,,1000)
plot(X, pbinom(X,10,0.4), type='l', lwd=2, xlab="X", ylab="F(X)", 
     main="CDF of Binomial(10, 0.4), Magnified")
abline(h=0.95, col='red', lty=2, lwd=2)
abline(h=pbinom(7,10,0.4), col='blue', lwd=2, lty=2)
legend("topleft", c("95% Level", "F(7)"), fill = c("red", "blue"))
stop()

X1 = seq(0.5,1,,1000)
plot(X1, qbinom(X1,10,0.4), type="l", lwd=2, xlab="X", ylab="Q(X)", 
     main = "Quantile of Binomial(10, 0.4), Magnified")
abline(v=0.95, col='red', lwd=2, lty=2)
legend("topleft", c("95% Level"), fill = c("red"))
stop()

c = 7
delta = (pbinom(7,10,0.4)-0.95)/dbinom(7,10,0.4)
X2 = seq(0,1,,1000)
plot(X2, (1-pbinom(7,10,X2))+delta*dbinom(7,10,X2), type="l", lwd=2, xlab="p",
     ylab = expression(paste(beta,"(p)")), main = "Power Curve for p")
abline(v=0.4, lwd=2)
stop()
