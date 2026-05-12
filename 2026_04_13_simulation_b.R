observations = c(145, 110, 86, 94, 65)
expected = c(0.3, 0.22, 0.18, 0.2, 0.1)

test = chisq.test(observations, expected)
test
