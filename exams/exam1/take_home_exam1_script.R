# Pranuj Mandavia - BIOL 4200 Section 01 - Take Home Exam 1 Script


library(tidyverse) # get tidyverse installed and ready

# ----------------------------- Question 1A ----------------------------------

# install and run package for reading excel files

install.packages("readxl")  
library(readxl)

# read the excel file 

ascaris_data <- read_excel("Ascaris_Cell_Metrics.xlsx")

# convert file to csv format

write.csv(ascaris_data, file = "Ascaris_Cell_Metrics.csv", row.names = FALSE)

# load csv file into R

ascaris_csv <- read.csv("Ascaris_Cell_Metrics.csv")

# make sure the data loaded correctly

head(ascaris_csv)       
dim(ascaris_csv)       
str(ascaris_csv)        
summary(ascaris_csv)


# ----------------------------- Question 1B ----------------------------------

# round each statistic to 2 decimal places for the Length column
# we use 0.25 for the first quantile and 0.75 for the third quantile 

min_val    <- round(min(ascaris_csv$Length, na.rm = TRUE), 2)
q1_val     <- round(quantile(ascaris_csv$Length, 0.25, na.rm = TRUE), 2)
median_val <- round(median(ascaris_csv$Length, na.rm = TRUE), 2)
mean_val   <- round(mean(ascaris_csv$Length, na.rm = TRUE), 2)
q3_val     <- round(quantile(ascaris_csv$Length, 0.75, na.rm = TRUE), 2)
max_val    <- round(max(ascaris_csv$Length, na.rm = TRUE), 2)

# check the values in terminal

min_val
q1_val
median_val
mean_val
q3_val
max_val

# or we can do it like this using summary, but this only shows one decimal place

round(summary(ascaris_csv$Length), 2)


# ----------------------------- Question 1C ----------------------------------

# get the average cell length and width for each age group
# we use group_by() splits the data by age groups
# we use summarize() to calculate the average length and width for each group

age_means <- ascaris_csv %>%
  group_by(Age) %>%
  summarize(Mean_Length = round(mean(Length), 2),
            Mean_Width = round(mean(Width), 2))

glimpse(age_means)


# ----------------------------- Question 1D ----------------------------------

# we use ggplot() to initialize the plot with ascaris_csv and aes() maps width to x-axis and length to y-axis
# we use geom_point() to add the scatterplot points 
# we use labs() to set the title, x-axis label, y-axis label, and figure caption
# we use theme_minimal() to give the plot a minimal background theme
# we use theme() to center and bold the plot title 
# hjust controls horizontal position, face controls font style

ggplot(ascaris_csv, aes(x = Width, y = Length)) +
  geom_point(color = "blue", alpha = 0.5, size = 1) +
  labs(title = "Ascaris Round Worm Cell Dimensions",
       x = "Cell Width",
       y = "Cell Length",
       caption = "Figure 1: Scatterplot of cell width vs. cell length for 500 Ascaris round worm cells") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"))


# ----------------------------- Question 2A ----------------------------------

# load csv file into R 

tusk_data <- read.csv("tusk_dataset.csv")

# calculate the mean tusk length and round to 3 decimal places

tusk_mean <- round(mean(tusk_data$Tusk_Length), 3)

# calculate the stdev of tusk length and round to 3 decimal places

tusk_sd <- round(sd(tusk_data$Tusk_Length), 3)

# calculate the standard error (sd / sqrt(sample_size)) and round to 3 decimal places

tusk_se <- round(tusk_sd / sqrt(251), 3)

# calculate 95% CI using Z = 1.96 (mean +/- z * SE) and round to 3 decimal places

ci_lower <- round(tusk_mean - 1.96 * tusk_se, 3)
ci_upper <- round(tusk_mean + 1.96 * tusk_se, 3)

# view all values in the terminal

tusk_mean
tusk_sd
tusk_se
ci_lower
ci_upper


# ----------------------------- Question 2B ----------------------------------

# calculate the Z-score for each observation 
# formula for Z-score is (value - mean) / sd

tusk_data$Z_Score <- (tusk_data$Tusk_Length - tusk_mean) / tusk_sd

# check if the new column was added

head(tusk_data)


# ----------------------------- Question 2C ----------------------------------

# we use qnorm() to get the Z-score for a given percentile

z_32 <- qnorm(0.32)

# then we convert back to raw value using (mean + Z * sd), rounded to 3 decimal places

length_32 <- round(tusk_mean + z_32 * tusk_sd, 3)
length_32


# ----------------------------- Question 2D ----------------------------------

# we need to get the Z-score at the 32nd percentile, rounded to 3 decimal places
# we use qnorm() to directly get the Z-score for a given percentile

z_score_32 <- round(qnorm(0.32), 3)
z_score_32


# ----------------------------- Question 5 ----------------------------------

# we are going to do a one-sample Z-test for the back pain drug

z_stat <- (5.1 - 6.5) / (2.8 / sqrt(45))

p_value <- pnorm(z_stat)  # one-tailed test (left side for alt hypothesis)

# check the values in the terminal

round(z_stat, 3)
round(p_value, 4)

