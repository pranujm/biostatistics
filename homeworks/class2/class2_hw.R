# Pranuj Mandavia - Biostatistics Class 2 Homework

install.packages('tidyverse') # install package
library(tidyverse) # open package


# create a data frame of the csv file to access specific info 

fish_data <- read.csv('fish.csv') 


head(fish_data) # get first 5 rows of data
tail(fish_data) # get last 5 rows of data
summary(fish_data) # get all info for all data in the file 


# get the mean fish length
# since some rows of data have only commas, and are different data types than 
# the length_mm column values, we can't use the mean function yet
# let's use na.rm = TRUE to remove missing (NA) values

mean_fish_length <- mean(fish_data$length_mm, na.rm = TRUE)
mean_fish_length



