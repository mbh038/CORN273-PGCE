# Hardy-Weinberg Goodness of Fit Test
# 08-12-2026
# Michael Hunt

# This script carries out a chi square goodness of fit test given genotype
# counts for a two allele gene locus. These are compared with expected counts
# under a null hypothesis that the population is in Hardy-Weinberg equilibrium.
# The alleles here are referred to as A and B

# observed counts
# change the values for the genotype counts to be those in your example
observed <- c(AA = 20, AB =  79, BB =  22)   
N <- sum(observed)

# allele frequencies
p <- (2 * observed["AA"] + observed["AB"]) / (2 * N)
q <- 1 - p


# expected counts
expected <- N * c(p^2, 2 * p * q, q^2)
expected

# calculate the chi-squared (X2) statistic
X2 <- sum((observed - expected)^2 / expected)
X2

# calculate p-value
pchisq(X2, df = 1, lower.tail = FALSE)

