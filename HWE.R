# observed counts
# change the values for the genotye numbers to be those in your example
observed <- c(AA = 20, Aa =  79, aa =  22)   
N <- sum(observed)

# allele frequencies
p <- (2 * observed["AA"] + observed["Aa"]) / (2 * N)
q <- 1 - p

# expected counts
expected <- N * c(p^2, 2 * p * q, q^2)

# calculate the chi-squared (X2) statistic
X2 <- sum((observed - expected)^2 / expected)

# calculate p-value
pchisq(X2, df = 1, lower.tail = FALSE)

