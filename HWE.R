# observed counts
observed <- c(AA = 16, Aa =  23, aa =  11)   
N <- sum(observed)

# allele frequencies
p <- (2 * observed["AA"] + observed["Aa"]) / (2 * N)
q <- 1 - p

# expected counts
expected <- N * c(p^2, 2 * p * q, q^2)

# calculate chi-squared (X2 )statistic
X2 <- sum((observed - expected)^2 / expected)

# calculate p-value
pchisq(X2, df = 1, lower.tail = FALSE)
