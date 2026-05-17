# Pranuj Mandavia - BIOL 4200 Section 01 - Class 7 Script


# use rnorm to calculate the normal distribution of the height of 10 women

female_height_10 <- rnorm(n = 10, mean = 64, sd = 2.5)

summary(female_height_10)
hist(female_height_10)


# polar bear exercise

calculated_z <- (895 - 1000) / 225

# use pnorm to calculate the cumulative density function using the weight of the polar bear

?pnorm
pnorm(calculated_z, 0, 1)
pnorm(895, mean = 1000,sd = 225)


# SAT score practice exercise
# use rnorm to calculate normal distribution of the scores

sat_score <- rnorm(590, mean = 500, sd = 100)

summary(sat_score)
hist(sat_score)

