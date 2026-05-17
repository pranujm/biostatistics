# Pranuj Mandavia - BIOL 4200 Section 01 - Class 8 Script

# Chapter 21 - Samples & Distributions


# ---------------------------- 21.1 - Samples --------------------------------


# pick 2 sets of 6 numbers from 1 to 49 

lotto1 <- sample(49, 6, replace = FALSE)
lotto2 <- sample(49, 6, replace = FALSE)

lotto1
lotto2


# ---------------------- 21.2 - Sample Distribution --------------------------


# uniform distribution

unif <- c(1:8)
unif

# mean of uniform distribution

mean_unif <- mean(unif)
mean_unif

# standard deviation of uniform distribution

stdev_unif <- sd(unif)
stdev_unif

# histogram of uniform distribution

hist(unif, main = "Uniform Distribution", xlab = " ")

# calculate the sample mean for each sample taken (use sample size of 3)
# use set.seed() to ensure the same result when the user starts with the same seed each time the process is ran

set.seed(211)

sample_means <- c( )

for(i in 1:1000){
  
  sample_means[i] <- mean(sample(8, 3, replace = TRUE))
}

hist(sample_means, xlim = c(0,8), main = "Sample Size of 3", xlab = "Sample Means")

# sample size of 10

for(i in 1:1000){
  
  sample_means[i] <- mean(sample(8, 10, replace = TRUE))
}

hist(sample_means, xlim = c(0,8), main = "Sample Size of 10", xlab = "Sample Means")

# sample size of 30

for(i in 1:1000){
  
  sample_means[i] <- mean(sample(8, 30, replace = TRUE))
}

hist(sample_means, xlim = c(0,8), main = "Sample Size of 30", xlab = "Sample Means")

# sample size of 50

for(i in 1:1000){
  
  sample_means[i] <- mean(sample(8, 50, replace = TRUE))
}

hist(sample_means, xlim = c(0,8), main = "Sample Size of 50", xlab = "Sample Means")


# ----------------------- 21.4 - Normal Distribution --------------------------


# use pnorm(q, mean, sd, lower.tail) to calculate probabilities, z-scores, tail area distributions
# q = vector of quantiles, lower.tail = TRUE by default

pnorm(0, 0, 1) # get the area of the distribution left of 0

# find the area of a normal curve  the right of 1 using upper tail

pnorm(1, 0, 1, FALSE)

# now do it using lower tail

1 - pnorm(1, 0, 1)

# find percentile of man of height 72 inches, mean = 70 inches, stdev = 3 inches

pnorm(72, mean = 70, sd = 3)

# find percentile of men taller than 72 inches using upper tail

pnorm(72, mean = 70, sd = 3, FALSE)

# if we want a certain x-value given the probability, we use qnorm
# qnorm(p, mean, sd, lower.tail), p = probability, lower.tail = TRUE by default

qnorm(0.40, mean = 70, sd = 3) # how tall is a man in the 40th percentile



