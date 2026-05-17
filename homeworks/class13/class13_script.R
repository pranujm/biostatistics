# Pranuj Mandavia - BIOL 4200 Section 01 - Class 13 Script

library(tidyverse)

# ------------------------------- PART 1 -----------------------------------


# calculate covariance using nutrients.csv

# read in the data 

nutrients <- read.csv("nutrients.csv")
nutrients

# use the cov() function to calculate covariance between nutrients & abundance

cov(nutrients$nutrient, nutrients$abundance)

# can also use the covariance formula to get the same result
# covariance formula is sum((x - mean(x)) * (y - mean(y))) / (N - 1)

x <- nutrients$nutrient
y <- nutrients$abundance

# get the result of the formula (same as the cov() function result)

result <- sum((x - mean(x)) * (y - mean(y))) / (length(x) - 1)
result


# ------------------------------- PART 2 -----------------------------------


# call frequency correlation of temperature x and frequency y
# plot and calculate covariance

# read in the data

callfreq <- read.csv("callfreq.csv")
callfreq

# plot temperature x and frequency y

plot(callfreq$temperature, callfreq$frequency,
     xlab = "Temperature (°C)",
     ylab = "Call Frequency",
     main = "Tree Frog Call Frequency vs Temperature",
     pch = 19)

# use the cov() function to calculate covariance

cov(callfreq$temperature, callfreq$frequency)

# use the covariance formula to calculate covariance

x <- callfreq$temperature
y <- callfreq$frequency

# get the result (same as cov() function result)

result <- sum((x - mean(x)) * (y - mean(y))) / (length(x) - 1)
result


# ------------------------------- PART 3 -----------------------------------


# problem with covariance - use cor.test() or cor() on nutrients.csv

# using cor() function on nutrients.csv

cor(nutrients$nutrient, nutrients$abundance)

# using cor.test() function also gives p-value and confidence interval

cor.test(nutrients$nutrient, nutrients$abundance)

# can also use the actual formula for correlation coefficient
# formula is cov(x,y) / (sd(x) * sd(y))

x <- nutrients$nutrient
y <- nutrients$abundance

result <- cov(x, y) / (sd(x) * sd(y))
result


# ------------------------------- PART 4 -----------------------------------


# calculate cor() and t-statistic for frequency using callfreq.csv

# use cor() function on callfreq.csv for frequency

r <- cor(callfreq$temperature, callfreq$frequency)
r

# calculate t-statistic using the formula 
# the formula is result * sqrt(N-2) / sqrt(1 - result^2)

N <- length(callfreq$temperature)
t_stat <- r * sqrt(N - 2) / sqrt(1 - r^2)
t_stat

# calculate df value for callfreq.csv

df <- N - 2
df

# use cor.test() function to verify r, t_stat, and get p-value
# use alternative = 'greater' to specify one-tailed test (HA: r > 0)

cor.test(callfreq$temperature, callfreq$frequency, alternative = "greater")


# ------------------------------- PART 5 -----------------------------------


# correlate age and total cholesterol
# create plot, calculate covariance, calculate p, t, and r values

# read in the data
framingham <- read.csv("framingham.csv")

# plot age x vs total cholesterol y

plot(framingham$age, framingham$totchol,
     xlab = "Age (years)",
     ylab = "Total Cholesterol (mg/dL)",
     main = "Age vs Total Cholesterol - Framingham Study",
     pch = 19)

# calculate covariance for framingham.csv

cov(framingham$age, framingham$totchol)

# calculate Pearson R with all statistics (r, t, p)

cor.test(framingham$age, framingham$totchol)


# ------------------------------- PART 6 -----------------------------------


# determine whether r-value for age vs. bp is different for males and females
# correlate both groups and calculate stats to tell the difference

# split sex into male and female groups

males <- subset(framingham, sex == 1)
females <- subset(framingham, sex == 2)

# correlate age vs sysbp for each group separately

cor_male <- cor.test(males$age, males$sysbp)
cor_female <- cor.test(females$age, females$sysbp)

# view the results for each group

cor_male
cor_female

# fisher's Z transformation to test if r values are significantly different
# use cocor package to use this function

install.packages("cocor")
library(cocor)

n_male <- sum(complete.cases(males[, c("age", "sysbp")]))
n_female <- sum(complete.cases(females[, c("age", "sysbp")]))

cocor.indep.groups(cor_male$estimate, cor_female$estimate, n_male, n_female)


# ------------------------------- PART 6 -----------------------------------


# create a correlations matrix plot for framingham.csv 

# install and load corrplot package

install.packages("corrplot")
library(corrplot)

# select the relevant variables

vars <- c("totchol", "age", "sysbp", "diabp", "cigpday", "bmi", "heartrte")

# split into male and female groups

males <- subset(framingham, sex == 1)
females <- subset(framingham, sex == 2)

# create correlation matrices

cor_male <- cor(males[, vars])
cor_female <- cor(females[, vars])

# plot for male group

corrplot(cor_male, 
         method = "circle",
         type = "full",
         tl.col = "red",
         title = "Males - Framingham Correlations",
         mar = c(0, 0, 2, 0))

# plot for female group

corrplot(cor_female, 
         method = "circle",
         type = "full",
         tl.col = "red",
         title = "Females - Framingham Correlations",
         mar = c(0, 0, 2, 0))







