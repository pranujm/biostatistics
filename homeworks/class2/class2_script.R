# Biostatistics - Class 2 Script

install.packages('tidyverse') # install package
library(tidyverse) # open package

num <- 7/8 # R is a calculator
num 


# math operators 

seven <- 7
eight <- 8

seven/eight
seven*eight
seven-eight
seven+eight

# order of operations

2+7*3 # multiplication first
(2+7)*3 # parenthesis first


# vectors

vector_a <- c(1, 2, 3) # number vector
vector_a 

vector_b <- c('a', 'biostats', 'c') # character vector
vector_b

vector_c <- c(1, 22, 3)
vector_c

mean(vector_a) # find average of all numbers in vector
mean(vector_b) # warning message: vector_b has strings, not numbers

vector_b2 <- c(6, 'biostats', 7) # vector with strings and numbers
vector_b2

mean(vector_b2) # warning message: can't find mean with strings in vector


# data frames

df1 = data.frame(column1 = c('A', 'B', 'C'),
                 column2 = c(1738, 69, 21),
                 column3 = c('hello', 'its', 'me'))

head(df1) # get first 5 rows of data
tail(df1) # get last 5 rows of data

# get all information on values in the vector, depending on data type

summary(df1$column1) # finds length, class, and mode of vector
summary(df1$column2) # finds min, max, mean, median, etc. of vector
summary(df1$column3) # same as column1 since both are char vectors


# create a data frame of the csv file so we can access specific info

storms <- read.csv('TropicalCycloneData.csv') 

class(storms) # storms object is a data frame
class(storms$Year) # Year values are integers
class(storms$NumberTropicalCyclones) # Number of cyclones values are integers

# find max number of tropical storms 

max(storms$NumberTropicalCyclones)

# get all values from row 5

storms[5,]

# get all values from column 2

storms[,2]

storms[21,1] # get value in 21st row, 1st column

glimpse(storms) # shows number of rows & columns of data frame and all data

# get all data from every year before 2004, including 2004
# install tidyverse package to use filter function

first_5_rows <- filter(storms, Year <= 2004)
first_5_rows


