p0 = c(9/16, 3/16, 3/16, 1/16)
X = c(315, 101, 108, 32)
n = 556
df = 3

T = 0
for(i in 1:4) {
  
  a = (X[i] - n*p0[i])^2 / (n*p0[i])
  T = T + a
    
}
1 - pchisq(T, df=df)