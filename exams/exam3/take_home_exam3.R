# Pranuj Mandavia - BIOL 4200 Section 01 - Take-home Exam 3 Script


# install all needed libraries

library(tidyverse)
library(palmerpenguins)
library(car)
library(lmtest)
library(dunn.test)


# ------------------------------ QUESTION 01 ---------------------------------


# remove all rows with missing values
penguins_clean <- na.omit(penguins)

# build multiple linear regression model

model <- lm(body_mass_g ~ bill_length_mm + flipper_length_mm + bill_depth_mm, data = penguins_clean)
summary(model)


# test all four assumptions

# linearity: check residuals vs fitted plot
plot(model, which = 1)

# normality of residuals: shapiro-wilk test
shapiro.test(residuals(model))

# homoscedasticity: breusch-pagan test
bptest(model)

# no multicollinearity: variance inflation factors
vif(model)

# plot of fitted vs actual values 

penguins_clean$fitted <- fitted(model)

ggplot(penguins_clean, aes(x = fitted, y = body_mass_g)) +
  geom_point(alpha = 0.6, color = "steelblue") +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "red") +
  labs(x = "Fitted Body Mass (g)",
       y = "Observed Body Mass (g)",
       title = "Observed vs. Fitted Values: Multiple Linear Regression") +
  theme_classic(base_size = 13) +
  coord_cartesian(xlim = c(2500, 6500), ylim = c(2500, 6500))


# ------------------------------ QUESTION 02 ---------------------------------


# filter out all rows where sex is NA
penguins_sex <- penguins[!is.na(penguins$sex), ]

# binary values for sex: male = 1, female = 0
penguins_sex$sex_binary <- ifelse(penguins_sex$sex == "male", 1, 0)

# fit logistic regression model

log_model <- glm(sex_binary ~ bill_length_mm + bill_depth_mm,
                 data = penguins_sex,
                 family = binomial)

# view model summary
summary(log_model)

# get odds ratios by exponentiating coefficients

exp(coef(log_model))

# get confidence intervals for odds ratios
exp(confint(log_model))

# predicted probabilities
predicted_probs <- predict(log_model, type = "response")

# convert probabilities to predicted classes using 0.5 threshold
predicted_class <- ifelse(predicted_probs >= 0.5, 1, 0)

# confusion matrix
table(Predicted = predicted_class, Actual = penguins_sex$sex_binary)

# overall accuracy
mean(predicted_class == penguins_sex$sex_binary)

# plot for predicted probability of penguin sex

penguins_sex$predicted_prob <- predicted_probs

ggplot(penguins_sex, aes(x = bill_length_mm, y = predicted_prob, color = bill_depth_mm)) +
  geom_point(alpha = 0.6) +
  labs(x = "Bill Length (mm)",
       y = "Predicted Probability of Being Male",
       color = "Bill Depth (mm)",
       title = "Logistic Regression: Predicted Probability of Male Sex") +
  theme_classic(base_size = 13) +
  ylim(0, 1)


# ------------------------------ QUESTION 03 ---------------------------------


# build contingency table of species by island
species_island_table <- table(penguins$species, penguins$island)

# display the contingency table
print(species_island_table)

# calculate expected cell counts manually
chi_test <- chisq.test(species_island_table)

# view expected counts
chi_test$expected

# check which cells have expected counts less than 5 (assumption violation)
chi_test$expected < 5

# run the chi-square test of independence

summary(chi_test)
print(chi_test)

# plot of species distribution by island

species_island_df <- as.data.frame(species_island_table)
colnames(species_island_df) <- c("Species", "Island", "Count")

ggplot(species_island_df, aes(x = Island, y = Count, fill = Species)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(x = "Island",
       y = "Count",
       fill = "Species",
       title = "Penguin Species Distribution by Island") +
  theme_classic(base_size = 13) +
  scale_y_continuous(expand = c(0, 0), limits = c(0, max(species_island_df$Count) * 1.1))


# ------------------------------ QUESTION 04 ---------------------------------

# shapiro-wilk test for normality within each species
by(penguins_clean$body_mass_g, penguins_clean$species, shapiro.test)

# levene's test for equality of variances across species
leveneTest(body_mass_g ~ species, data = penguins_clean)

# run kruskal-wallis test comparing body mass across species
kruskal.test(body_mass_g ~ species, data = penguins_clean)

# dunn's post-hoc test for pairwise comparisons
dunn.test(penguins_clean$body_mass_g, penguins_clean$species, method = "bonferroni")

# boxplot of body mass by species

ggplot(penguins_clean, aes(x = species, y = body_mass_g, fill = species)) +
  geom_boxplot(outlier.shape = 16, outlier.size = 2) +
  labs(x = "Species",
       y = "Body Mass (g)",
       title = "Body Mass by Penguin Species") +
  theme_classic(base_size = 13) +
  theme(legend.position = "none") +
  scale_y_continuous(expand = c(0, 0), limits = c(2000, 7000))


# ------------------------------ QUESTION 05 ---------------------------------
