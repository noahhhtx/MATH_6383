library(MASS)

mean_vector = matrix(c(3,8), 2, 1)
cov_matrix = matrix(c(1,1,1,2), 2, 2)
sample = mvrnorm(100, mean_vector, cov_matrix)

corr = cov_matrix[2,1] / sqrt( cov_matrix[1,1] * cov_matrix[2,2]  )
sample_corr = cor(sample[,1], sample[,2])

est_mean_vector = matrix(c(mean(sample[,1]), mean(sample[,2])), 2, 1)
est_cov_matrix = cov(sample)