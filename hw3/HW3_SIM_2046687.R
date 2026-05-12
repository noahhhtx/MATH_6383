# Noah Harrison 2046687

library(tidyverse)
set.seed(1984)

stop <- function(){
  readline(prompt="Press ENTER to continue.\n")
}

# Q1

MSE_MM <- function(theta, n) {
  return( (theta^2) / (3*n) )
}
MSE_MLE <- function(theta, n) {
  return( (2*(theta^2)) / ((n+1)*(n+2)) )
}

est = c("MM", "MLE")
est_cols = c("red","blue")
n = seq(0, 15, , 15)
theta = seq(0, 15, , 1000)

plot(n, MSE_MM(1, n), col='red', type='l', lwd=2, main = expression(paste("MSE Comparison of MM and MLE for ", theta, " = 1")), xlab="n", ylab="MSE")
lines(n, MSE_MLE(1,n), col='blue', lwd=2)
legend("topright", legend=est, fill=est_cols, title="Estimator")
stop()

plot(theta, MSE_MM(theta, 25), col='red', type='l', lwd=2, main = expression(paste("MSE Comparison of MM and MLE for n = 25")), xlab=expression(theta), ylab="MSE")
lines(theta, MSE_MLE(theta, 25), col='blue', lwd=2)
legend("topright", legend=est, fill=est_cols, title="Estimator")
stop()

# Q2

p <- function(theta) {
  return( pnorm(Inf, mean = theta) - pnorm(0, mean = theta) ) 
}

se <- function(theta, n) {
  return( exp(-(theta^2 / 2)) / sqrt(2*pi*n) )
}

CI_asymptotic <- function(theta, n, a) {
  h = qnorm(1-a/2) * se(theta,n)
  return(c(p(theta) - h, p(theta) + h))
}

xmin = NULL
xmax = NULL
ymin = 0
ymax = NULL
plot_curve = TRUE
theta = 1
a = 0.05
n = c(10, 30, 100)
data = matrix(NA, nrow=3, ncol=1000)
cols = c('red', 'blue', 'green3')
cols_alt = c("red3", "blue3", "green4")
intervals = matrix(NA, nrow=3, ncol=4)
for(j in 1:3){
  v = NULL
  for(i in 1:1000){
    sample = rnorm(n[j], mean=theta)
    xbar = mean(sample)
    v = c(v, p(xbar))
  }
  data[j,1:1000] = v
  if(is.null(xmin)) { xmin = min(density(v)$x) }
  else if(xmin > min(density(v)$x)) { xmin = min(density(v)$x) }
  if(is.null(xmax)) { xmax = max(density(v)$x) }
  else if(xmax < max(density(v)$x)) { xmax = max(density(v)$x) }
  if(is.null(ymax)) { ymax = max(density(v)$y) }
  else if(ymax < max(density(v)$y)) { ymax = max(density(v)$y) }
  CI = c(quantile(v, a/2), quantile(v, 1-a/2))
  print(CI)
  intervals[j,1:2] = CI[1:2]
  intervals[j,3:4] = CI_asymptotic(theta, n[j], a)
}
for(j in 1:3){
  if(plot_curve){
    plot(density(data[j,1:1000]), col=cols[j], lwd=2, xlim=c(xmin, xmax), ylim=c(ymin,ymax), xlab="Value",
         main=expression(paste("Simulated Densities and 95% Confidence Intervals for ", hat(Psi))))
    plot_curve = FALSE
  }
  else{
    lines(density(data[j,1:1000]), lwd=2, col=cols[j])
  }
  #lines(sort(density(data[j,1:1000])$x), dnorm(sort(density(data[j,1:1000])$x), mean=p(theta), sd=se(theta,n[j])), lwd=1, col=cols[j])
  abline(v=intervals[j,1], col=cols[j], lwd=2, lty=3)
  abline(v=intervals[j,2], col=cols[j], lwd=2, lty=3)
  #stop()
}
legend("topright", legend=n, fill = cols, title="N")
stop()
girth=40
plot_lines = TRUE
for(j in 1:3){
  sample = data[j,1:1000]
  dens = density(sample)
  val = n[j]
  if(plot_lines){
    plot(segments(x0=intervals[j,1], x1=intervals[j,2],y0=j+0.25,lwd=girth, col='red'), xlim=c(min(intervals),max(intervals)), ylim=c(0.5, 3.5), xlab="Value", ylab="", yaxt='n', main=expr(paste("95% CIs for Simulated and Asymptotic ", hat(Psi))))
    axis(2, las=2, tck=0, at = c(1,2,3), labels = c("10","30","100"))
    mtext("n", side=2, las=2, line=3)
    plot_lines = FALSE
  }
  lines(segments(x0=intervals[j,1], x1=intervals[j,2],y0=j+0.25, lend = "butt", col='red', lwd=girth))
  lines(segments(x0=intervals[j,3], x1=intervals[j,4],y0=j-0.25,lend = "butt", col='blue', lwd=girth))
}
legend("topright", legend=c("Simulated", "Asymptotic"), fill=c("red","blue"), title="Distribution")
stop()