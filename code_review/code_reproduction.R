# Pranuj Mandavia - BIOL 4200 - Reproduction of Charlie Tang's Code


# first he installs these libraries 

library(tidyverse)
library(car)
library(corrplot)

# then he imports the dataset
liver <- read.csv("LiverTxData.csv")

# then he changes column names of dataset to improve readability 

colnames(liver)[9] <- 'tacrolimus'
colnames(liver)[11] <- 'prednisone'
colnames(liver)[12] <- 'HbA1c'
colnames(liver)[13] <- 'FPG'

# then he filters out missing (N/A) values for the important rows

liver_filter <- liver %>%
  filter(!is.na(tacrolimus)) %>%
  filter(!is.na(prednisone)) %>%
  filter(!is.na(FPG)) 

# not in original code, but I wanted to see the difference (removed 533 rows)

summary(liver)
summary(liver_filter) 

# then he uses shapiro-wilk test to check for normality in dataset
# the W value = 89266 and p-value is below threshold of 2.2e-16

shapiro.test(log(liver_filter$FPG))

# then he creates a linear model using the dataset
model <- lm(log(FPG) ~ tacrolimus + prednisone, data = liver_filter)

# then he checks to make sure all linear regression assumptions are met

summary(model)
plot(model)

# then he runs VIF on the model to check the variance inflation factor
vif(model)

# then he runs a correlation matrix test on the filtered dataset
correlations <- cor(liver_filter[, c('tacrolimus', 'prednisone', 'FPG')])

# then he visualizes the matrix using a correlation plot
corrplot(correlations, method = 'ellipse', type = 'upper')

# then he makes the FPG vs tacrolimus plot

ggplot(liver_filter, aes(x = tacrolimus, y = FPG)) +
  geom_point(alpha = 0.3, color = "darkblue") +
  geom_smooth(method = "lm", color = "red") +
  theme_minimal() +
  labs(title = "Effect of Tacrolimus on FPG",
       x = "Tacrolimus (ng/ml)",
       y = "FPG (mg/dl)")

# lastly he makes the FPG vs prednisone plot

ggplot(liver_filter, aes(x = prednisone, y = FPG)) +
  geom_point(alpha = 0.3, color = "darkgreen") +
  geom_smooth(method = "lm", color = "red") +
  theme_minimal() +
  labs(title = "Effect of Prednisone on FPG",
       x = "Prednisone (mg)",
       y = "FPG (mg/dl)")

