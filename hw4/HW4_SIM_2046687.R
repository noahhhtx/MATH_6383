# Noah Harrison 2046687

set.seed(1984)
library(fields)
library(plotly)

stop <- function(){
  readline(prompt="Press ENTER to continue.\n")
}

log_likelihood <- function(n, p, mu, s, sigma, data) {
  
  main = -(n*p/2)*log(2*pi) -(n*p)*log(s) -(n/2)*log(det(sigma))
  sum = 0
  for(i in 1:n) {
    sum = sum + ( t(data[,i] - mu*one_vec) %*% solve(sigma) %*% (data[,i] - mu*one_vec) )[1]
  }
  return( main - ( sum / (2*s^2) ) )
  
}

special_matrix <- function(p, psi) {
  
  m = matrix(0, p, p)
  for(i in 1:p) {
    for(j in 1:p) {
      m[i,j] = exp( -abs(i-j)/psi )
    }
  }
  
  return(m)
  
}

n = 100
p = 5

# You might need to set the working directory to the same directory as the source file.
data = read.table("Feb23.txt")
data_matrix = t(as.matrix(data))
id_mat = diag(5)
one_vec = matrix(1, p, 1)

# computing the MLE of mu as obtained analytically
Xbar = (1/n) * rowSums(data_matrix)
mu_hat = ( t(one_vec) %*% solve(id_mat) %*% Xbar  ) / ( t(one_vec) %*% solve(id_mat) %*% one_vec )
mu_hat = mu_hat[1] 

# computing the MLE of sigma^2 as obtained analytically
sum = 0
for(i in 1:n) {
  vec = data_matrix[,i]
  vec = vec - mu_hat * one_vec
  sum = sum + ( t(vec) %*% solve(id_mat) %*% vec )[1]
}
sigma_sq_hat = sum / (n*p)
sigma_hat = sqrt(sigma_sq_hat)

# graphing the log-likelihood function
ll_p1 <- function(par) {
  
  mu_ = par[1]
  s_ = par[2]
  
  res = log_likelihood(n, p, mu_, s_, id_mat, data_matrix)
  return(-res)
  
}

mu_space = seq(-2,2,,200)
sigma_space = seq(0.05,2,,200)
par = make.surface.grid(list(mu_space,sigma_space))
log_lik = apply(par, 1, ll_p1)
log_lik = pmin(log_lik, 5000)
log_lik = -log_lik
stop()

# The program might crash here.
image.plot(as.surface(par,log_lik), xlab=expression(mu), ylab=expression(sigma))
title(expression(paste("Surface Plot of ", mu, " and ", sigma^2)))
points(mu_hat, sigma_hat, col="black")
stop()

ll_mat = matrix(log_lik,200,200)
dev.off()
pl = plot_ly(x=sigma_space, y=mu_space, z=ll_mat, type='surface') %>%
  layout(title="<br><b>Surface Plot for \u03BC and \u03C3<b></br>",
         scene=list(xaxis=list(title="\u03C3"), yaxis=list(title="\u03BC"), 
                    zaxis=list(title="LL"))) %>%
  add_markers(x=sigma_hat, y=mu_hat, z=-ll_p1(c(mu_hat,sigma_hat)), marker = list(color='black'))
print(pl)
stop()

# numerical optimization of M1
res_1 = optim(c(runif(1,-10,10), runif(1,0.0001,10)), ll_p1)
res_1$par
-(res_1$value)
-(ll_p1(c(mu_hat, sigma_hat)))
stop()

ll_p2 <- function(psi) {
  
  mat = special_matrix(p, psi)
  tryCatch(
    {
      res = log_likelihood(n, p, 0, 1, mat, data_matrix)
      return(-res)
    },
    error=function(e){
      message("ERROR: Singular Matrix")
      return(NA)
    }
  )
  
}

# plotting ^phi
phi_space = seq(0,.Machine$integer.max,,10000)
phi_vals = -sapply(phi_space,ll_p2)
plot(phi_space, phi_vals, type='l', xlab=expression(phi), ylab="Log Likelihood", main=expression(paste("Log-Likelihood Graph of ", phi, " Across All Positive Integers")))
stop()
phi_space = seq(0,10,,50)
phi_vals = -sapply(phi_space,ll_p2)
plot(phi_space, phi_vals, type='l', xlab=expression(phi), ylab="Log Likelihood", main=expression(paste("Log-Likelihood Graph of ", phi, " on (0, 10]")))
stop()

# numerical optimization for M2
res_2 = optim(runif(1, 0, 10), ll_p2, method="Brent", lower=0, upper=10)
res_2$par
-(res_2$value)
stop()

# comparing results
log_likelihood(n, p, mu_hat, sigma_hat, id_mat, data_matrix)
log_likelihood(n, p, 0, 1, special_matrix(p, res_2$par), data_matrix)
stop()