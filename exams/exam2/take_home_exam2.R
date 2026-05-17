# Pranuj Mandavia - BIOL 4200 - Take-home Exam 2 - R Script

library(tidyverse)
library(car)

# ------------------------------- QUESTION 1 -------------------------------


# load in the calibration and sample data sets

calibration <- read.csv("calibration.csv")
samples <- read.csv("samplesheet.csv")

# rename the columns 

colnames(calibration) <- c("phosphorus", "absorption")
colnames(samples) <- c("sample", "layer", "absorption", "oxygen")

# fit the linear regression model 

cal_model <- lm(absorption ~ phosphorus, data = calibration)
summary(cal_model)

# extract the residuals and the fitted values for the assumption plots

residuals_df <- data.frame(fitted = fitted(cal_model), residuals = residuals(cal_model))

# plot the residuals vs the fitted to check the homoscedasticity

fig_resid <- ggplot(residuals_df, aes(x = fitted, y = residuals)) +
  geom_point(size = 3, color = "blue") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  labs(title = "Figure 1: Residuals vs Fitted Values (Calibration Model)",
       subtitle = "Assessing homoscedasticity assumption",
       x = "Fitted Values (Absorption)",
       y = "Residuals") +
  theme_classic(base_size = 13)

print(fig_resid)

# use the shapiro-wilk test to test the normality of residuals 
# if p > 0.05 then assumption is met

shapiro_result <- shapiro.test(residuals(cal_model))
print(shapiro_result)

# make a qq plot for a visual check of the residual normality

fig_qq <- ggplot(residuals_df, aes(sample = residuals)) +
  stat_qq(size = 3, color = "lightblue") +
  stat_qq_line(color = "darkgreen", linetype = "dashed") +
  labs(title = "Figure 2: Normal Q-Q Plot of Residuals",
       subtitle = "Assessing normality assumption",
       x = "Theoretical Quantiles",
       y = "Sample Quantiles") +
  theme_classic(base_size = 13)

print(fig_qq)

# extract the model coefficients

intercept <- coef(cal_model)[1]
slope <- coef(cal_model)[2]
r_squared <- summary(cal_model)$r.squared
p_value <- summary(cal_model)$coefficients[2, 4]

# print the regression results to the console

cat(sprintf("Intercept: %.6f\n", intercept))
cat(sprintf("Slope: %.6f\n", slope))
cat(sprintf("R-squared: %.6f\n", r_squared))
cat(sprintf("p-value (slope): %.2e\n", p_value))

# plot the calibration curve with the regression line and equation annotation

fig_cal <- ggplot(calibration, aes(x = phosphorus, y = absorption)) +
  geom_point(size = 4, color = "purple") +
  geom_smooth(method = "lm", se = TRUE, color = "darkblue", fill = "darkgreen", alpha = 0.3) +
  annotate("text",
           x = 5, y = 0.30,
           label = sprintf("y = %.5fx + %.5f\nR² = %.4f", slope, intercept, r_squared),
           hjust = 0, size = 4.5, color = "black") +
  scale_x_continuous(limits = c(0, 55), breaks = seq(0, 50, 10)) +
  scale_y_continuous(limits = c(0, 0.40), breaks = seq(0, 0.40, 0.05)) +
  labs(title = "Figure 3: Phosphorus Calibration Curve",
       subtitle = "Absorption as a function of known phosphorus concentration",
       x = "Phosphorus Concentration (µg/L)",
       y = "Absorption") +
  theme_classic(base_size = 13)

print(fig_cal)

# calculate phosphorus from absorption using the inverse of the regression equation

samples$phosphorus_predicted <- (samples$absorption - intercept) / slope

# summarize the predicted phosphorus by sediment layer

summary_df <- do.call(data.frame, aggregate(
  phosphorus_predicted ~ layer,
  data = samples,
  FUN = function(x) c(mean = mean(x), sd = sd(x), n = length(x))))

colnames(summary_df) <- c("layer", "mean", "sd", "n")
summary_df$se <- summary_df$sd / sqrt(summary_df$n)

print(summary_df)

# make a boxplot of the predicted phosphorus concentrations by layer

fig_box <- ggplot(samples, aes(x = layer, y = phosphorus_predicted, fill = layer)) +
  geom_boxplot(alpha = 0.7, outlier.shape = 21, outlier.size = 3) +
  geom_jitter(width = 0.1, size = 2, alpha = 0.6) +
  scale_fill_manual(values = c("a" = "lightblue", "b" = "orange", "c" = "pink")) +
  scale_y_continuous(limits = c(0, NA)) +
  labs(title = "Figure 4: Predicted Phosphorus Concentration by Sediment Layer",
       subtitle = "Derived from calibration curve (n = 14–15 per layer)",
       x = "Sediment Layer",
       y = "Predicted Phosphorus Concentration (µg/L)",
       fill = "Layer") +
  theme_classic(base_size = 13) +
  theme(legend.position = "none")

print(fig_box)

# print the full table of predictions

print(samples[, c("sample", "layer", "absorption", "phosphorus_predicted")])


# ------------------------------- QUESTION 2 -------------------------------


# convert layer to factor for grouping

samples$layer <- as.factor(samples$layer)

# one-way anova to test for differences in phosphorus among layers
# null hypothesis: mean phosphorus concentration is equal across all layers
# alternative hypothesis: at least one layer differs in mean phosphorus concentration

anova_model <- aov(phosphorus_predicted ~ layer, data = samples)
summary(anova_model)

# check the normality of anova residuals using shapiro-wilk

shapiro.test(residuals(anova_model))

# check the homogeneity of variances using levene's test

leveneTest(phosphorus_predicted ~ layer, data = samples)

# make a qq plot to visually test the normality of anova residuals

anova_resid_df <- data.frame(residuals = residuals(anova_model))

fig_anova_qq <- ggplot(anova_resid_df, aes(sample = residuals)) +
  stat_qq(size = 3, color = "blue") +
  stat_qq_line(color = "red", linetype = "dashed") +
  labs(title = "Figure 5: Q-Q Plot of ANOVA Residuals",
       subtitle = "Assessing normality assumption",
       x = "Theoretical Quantiles",
       y = "Sample Quantiles") +
  theme_classic(base_size = 13)

print(fig_anova_qq)

# use a tukey hsd test to identify which specific layers differ

tukey_result <- TukeyHSD(anova_model)
print(tukey_result)


# ------------------------------- QUESTION 3 -------------------------------


# use a pearson correlation to test the relationship between oxygen and phosphorus
# null hypothesis: there is no linear correlation between oxygen and phosphorus (r = 0)
# alternative hypothesis: there is a significant linear correlation between oxygen and phosphorus (r != 0)

# check the normality of both variables before running the pearson correlation

shapiro.test(samples$phosphorus_predicted)
shapiro.test(samples$oxygen)

# run the pearson correlation test

cor_result <- cor.test(samples$oxygen, samples$phosphorus_predicted, method = "pearson")
print(cor_result)

# make a scatter plot showing the relationship between oxygen and phosphorus

fig_cor <- ggplot(samples, aes(x = oxygen, y = phosphorus_predicted, color = layer)) +
  geom_point(size = 3, alpha = 0.8) +
  scale_color_manual(values = c("a" = "lightblue", "b" = "orange", "c" = "pink")) +
  annotate("text",
           x = min(samples$oxygen) + 0.1,
           y = max(samples$phosphorus_predicted) - 1,
           label = sprintf("r = %.3f\np = %.3e", cor_result$estimate, cor_result$p.value),
           hjust = 0, size = 4.5, color = "black") +
  labs(title = "Figure 6: Relationship Between Oxygen and Predicted Phosphorus",
       subtitle = "Pearson correlation by sediment layer",
       x = "Dissolved Oxygen",
       y = "Predicted Phosphorus Concentration (µg/L)",
       color = "Layer") +
  theme_classic(base_size = 13)

print(fig_cor)



















