setwd("~/MATH_6383/data")

set.seed(67)

data = read.table("final_review1.txt", header=TRUE)
X = data$x2
Y = data$x3
qqnorm(X)
qqnorm(Y)
diff = X-Y
test = t.test(diff, alternative='two.sided')
test_2 = t.test(X, Y, alternative='two.sided')
test_3 = t.test(X, Y, alternative='two.sided', paired=TRUE)

sample_cor = cor(data$x3, data$y)
N = 10000
cors = NULL
for(i in 1:N) {
  idx = sample(1:100, 100, replace=TRUE)
  samp_x = data$x3[idx]
  samp_y = data$y[idx]
  cors = c(cors, cor(samp_x, samp_y))
}
s_boot = sd(cors)
T = (sample_cor-0.5) / s_boot
pval = 1-pnorm(T)

data_2 = data.frame(data)
data_2$y = ifelse(data_2$y > 0, 1, 0)

model_1 = glm.fit(y~x2+x3, family=binomial, data=data_2)
