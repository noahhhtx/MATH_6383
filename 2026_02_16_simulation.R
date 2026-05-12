# Noah Harrison 2046687

set.seed(1984)
count = 0
for(j in 1:1000){
  v = NULL
  for(i in 1:10000){
    v = c(v, rbinom(1, size=1, prob=0.2))
  }
  phat = mean(v)
  se = sqrt( (phat*(1-phat)) / 10000 )
  lb = phat - (1.96) * se
  ub = phat + (1.96) * se
  if(0.2 < lb || 0.2 > ub) { count=count+1 }
}
print(count/1000)