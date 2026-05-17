#Call in Libraries
library(tidyverse)
library(car)
library(corrplot)


#Import data
liver <- read.csv("LiverTxData.csv")

#change column names for readability
colnames(liver)[9] <- 'tacrolimus'
colnames(liver)[11] <- 'prednisone'
colnames(liver)[12] <- 'HbA1c'
colnames(liver)[13] <- 'FPG'

#filter out NAs in rows of importance
liver_filter <- liver %>% 
  filter(!is.na(tacrolimus)) %>% 
  filter(!is.na(prednisone)) %>% 
  filter(!is.na(FPG))

# Shapiro-Wilk test for normality
shapiro.test(log(liver_filter$FPG))

#Create Linear model  
model <- lm(log(FPG) ~ tacrolimus + prednisone, data = liver_filter)

#check assumptions
summary(model)
plot(model)

#run VIF on model
vif(model)

#run correlation matrix
correlations <- cor(liver_filter[, c("tacrolimus", "prednisone", "FPG")])

#Visualize using correlations plot
corrplot(correlations, method = 'ellipse', type = 'upper')


# Plot FPG vs Tacrolimus
ggplot(liver_filter, aes(x = tacrolimus, y = FPG)) +
  geom_point(alpha = 0.3, color = "darkblue") +
  geom_smooth(method = "lm", color = "red") +
  theme_minimal() +
  labs(title = "Effect of Tacrolimus on FPG",
       x = "Tacrolimus (ng/ml)",
       y = "FPG (mg/dl)")

# Plot FPG vs Prednisone
ggplot(liver_filter, aes(x = prednisone, y = FPG)) +
  geom_point(alpha = 0.3, color = "darkgreen") +
  geom_smooth(method = "lm", color = "red") +
  theme_minimal() +
  labs(title = "Effect of Prednisone on FPG",
       x = "Prednisone (mg)",
       y = "FPG (mg/dl)")
