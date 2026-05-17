# Pranuj Mandavia - BIOL 4200 Section 01 - Class 18 R Script

# install packages

install.packages('MASS')
install.packages('gridExtra')
install.packages('psych')
install.packages('relaimpo')
install.packages('skimr')
install.packages('DescTools')
install.packages('gvlma')

# load in packages

library(MASS)
library(tidyverse)
library(gridExtra)
library(psych)
library(car)
library(relaimpo)
library(skimr)
library(DescTools)

# load in the iqsize.csv dataset

iqsize <- read.csv('iqsize.csv', header = TRUE)
skim(iqsize)

# create simple regression model: PIQ predicted by brain size

simple.model <- lm(PIQ ~ Brain, data = iqsize)
summary(simple.model)

glimpse(iqsize)

# fit the full model: PIQ predicted by weight, height, brain

model <- lm(PIQ ~ Weight + Height + Brain, data = iqsize)
summary(model)

library(gvlma)
gvlma(model)

outlierTest(model) # check the assumptions

vif(model) # check variance inflation factor on model

# stepwise selection (both directions) using AIC

step_model <- stepAIC(model, direction = 'both')
step_model$anova # shows which variables were added/dropped
summary(step_model)

# relative importance of predictors

calc.relimp(model, type = 'lmg', rela = TRUE)

vif(step_model) # VIF on final stepwise model

# -------------------------------------------------------------------------- #

migraine <- read.csv('migraine.csv') %>%
  glimpse()

# fit logistic regression: probability of relief ~ dose

logit_migraine <- glm(Relieved ~ Dose, 
                      data = migraine,
                      family = 'binomial')

summary(logit_migraine)

# model fit: pseudo R squared (McFadden)

PseudoR2(logit_migraine) 

# manual odds and probability calculation 

alpha <- coef(logit_migraine)[1] # intercept
beta <- coef(logit_migraine)[2] # slope (dose)

# odds and probability of relief at 5 mg

odds_5mg <- exp(alpha + beta * 5)
odds_5mg

# calculate probability score 

prob_5mg <- odds_5mg / (1 + odds_5mg)
prob_5mg

# plot migraine logistic curve

ggplot(migraine, aes(x = Dose, y = Relieved)) +
         geom_jitter(width = 0.1, height = 0.05, alpha = 0.4) +
         geom_smooth(method = 'glm', se = FALSE, color = 'red', method.args = list(family = 'binomial')) +
  theme_minimal()
         
# -------------------------------------------------------------------------- #

# load in the heart dataset

heart <- read.csv('heart.csv', header = TRUE)
glimpse(heart)

# convert the outcome to binary (1 = Unhealthy, 0 = Healthy)

heart$hd_binary <- ifelse(heart$hd == "Unhealthy", 1, 0)

# fit the logistic regression: probability of heart disease ~ age

logit_heart <- glm(hd_binary ~ age, data = heart, family = 'binomial')

summary(logit_heart)

# model fit: pseudo R-squared (McFadden)

PseudoR2(logit_heart)

# calculate the anual odds and probability 

alpha <- coef(logit_heart)[1]  # intercept
beta <- coef(logit_heart)[2]  # slope (age)

# odds and probability of heart disease at age 35 (example 1)

odds_55 <- exp(alpha + beta * 35)
odds_55

prob_55 <- odds_55 / (1 + odds_55)
prob_55

# odds and probability at age 65 (example 2)

odds_65 <- exp(alpha + beta * 65)
odds_65 

prob_65 <- odds_65 / (1 + odds_65)
prob_65

# plot the logistic curve for age ~ heart disease

ggplot(heart, aes(x = age, y = hd_binary)) +
  geom_jitter(width = 0.3, height = 0.05, alpha = 0.4) +
  geom_smooth(method = 'glm', se = FALSE, color = 'red', method.args = list(family = 'binomial')) +
  labs(title = "Logistic Regression: Age as Predictor of Heart Disease",
       x = "Age (years)",
       y = "Probability of Heart Disease (Unhealthy = 1)") +
  theme_minimal()








