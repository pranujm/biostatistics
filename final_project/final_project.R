# Pranuj Mandavia - BIOL 4200 (Biostatistics) Section 01 - Final Project Script


# load in all needed libraries

library(tidyverse)
library(scales)
library(ggpubr)
library(patchwork)

# load in the dataset

movies_raw <- read_csv("Animation_Movies.csv")
glimpse(movies_raw)
summary(movies_raw)

# clean & prepare the data

movies <- movies_raw %>%
  filter(status == "Released") %>%
  mutate(release_date = as.Date(release_date),
         year = as.integer(format(release_date, "%Y"))) %>%
  
  # remove rows with missing or zero values
  # require at least 50 votes for reliable ratings
  
  filter(!is.na(budget), budget > 0,
         !is.na(revenue), revenue > 0,
         !is.na(vote_average), vote_average > 0,
         !is.na(popularity), popularity > 0,
         !is.na(vote_count), vote_count >= 50)

summary(movies)
cat("\nrows after cleaning:", nrow(movies), "\n")


# descriptive overview: average revenue by decade

movies %>%
  mutate(decade = floor(year / 10) * 10) %>%
  group_by(decade) %>%
  summarise(n = n(),
            mean_revenue = mean(revenue),
            median_revenue = median(revenue)) %>%
  print()

# top 10 highest-grossing films

movies %>%
  arrange(desc(revenue)) %>%
  select(title, year, budget, revenue, vote_average) %>%
  slice_head(n = 10) %>%
  print()


# analysis 1: linear regression (budget vs revenue) 

# log-transform both variables since distributions are right-skewed

movies <- movies %>%
  mutate(log_budget = log10(budget),
         log_revenue = log10(revenue))

# fit the linear model

model <- lm(log_revenue ~ log_budget, data = movies)
summary(model)

# get key statistics

r_squared <- summary(model)$r.squared
p_value <- summary(model)$coefficients["log_budget", "Pr(>|t|)"]
slope <- coef(model)["log_budget"]

cat(sprintf("\nregression: r2 = %.3f | slope = %.3f | p = %.2e\n", r_squared, slope, p_value))

# diagnostic plots to check model assumptions

par(mfrow = c(2, 2))
plot(model, main = "regression diagnostics")
par(mfrow = c(1, 1))

# scatter plot of budget vs revenue with regression line

p1 <- ggplot(movies, aes(x = log_budget, y = log_revenue)) +
  geom_point(alpha = 0.35, colour = "steelblue", size = 1.8) +
  geom_smooth(method = "lm", colour = "red", linewidth = 1.2, se = TRUE) +
  stat_cor( method = "pearson",
            aes(label = paste(..r.label.., ..p.label.., sep = "~`,`~")),
            label.x = 5.5, label.y = 9.3, size = 4) +
  labs(title = "Does a Bigger Budget Mean More Revenue?",
       subtitle = "simple linear regression on log10-transformed values",
       x = "log10(production budget, usd)",
       y = "log10(box office revenue, usd)",
       caption = "source: tmdb animation movies dataset (kaggle)") +
  theme_bw(base_size = 13) +
  theme(plot.title = element_text(face = "bold"),
        plot.subtitle = element_text(colour = "grey40"))

print(p1)


# analysis 2: correlation + hypothesis test (vote average vs popularity) 

# spearman correlation used because popularity is heavily right-skewed

cor_test <- cor.test(movies$vote_average, movies$popularity, method = "spearman")
print(cor_test)

cat(sprintf("\nspearman rho = %.3f | p = %.2e\n", cor_test$estimate, cor_test$p.value))

# split movies into high-rated (>=7) and low-rated (<7) groups

movies <- movies %>%
  mutate(rating_group = ifelse(vote_average >= 7, "High (>= 7.0)", "Low (< 7.0)"))

table(movies$rating_group)

# mann-whitney u test - non-parametric because popularity is skewed

high_pop <- movies %>% filter(rating_group == "High (>= 7.0)") %>% pull(popularity)
low_pop <- movies %>% filter(rating_group == "Low (< 7.0)") %>% pull(popularity)

wilcox_test <- wilcox.test(high_pop, low_pop, alternative = "two.sided")
print(wilcox_test)

cat(sprintf("\nmann-whitney w = %.0f | p = %.2e\n", wilcox_test$statistic, wilcox_test$p.value))

# descriptive stats by rating group

movies %>%
  group_by(rating_group) %>%
  summarise(n = n(),
            mean_pop = mean(popularity),
            median_pop = median(popularity),
            sd_pop = sd(popularity)) %>%
  print()

# scatter plot: vote average vs popularity

p2a <- ggplot(movies, aes(x = vote_average, y = log10(popularity))) +
  geom_point(alpha = 0.3, colour = "purple", size = 1.6) +
  geom_smooth(method = "lm", colour = "orange", linewidth = 1.2, se = TRUE) +
  stat_cor(method = "spearman",
           aes(label = paste(..r.label.., ..p.label.., sep = "~`,`~")),
           label.x = 3, label.y = 3.8, size = 4) +
  labs(title = "Vote Average vs. Popularity",
       x = "vote average (0-10)",
       y = "log10(popularity score)") +
  theme_bw(base_size = 13) +
  theme(plot.title = element_text(face = "bold"))

print(p2a)

# boxplot: popularity by rating group

p2b <- ggplot(movies, aes(x = rating_group, y = log10(popularity), fill = rating_group)) +
  geom_boxplot(alpha = 0.7, outlier.alpha = 0.2, outlier.size = 1) +
  scale_fill_manual(values = c("High (>= 7.0)" = "turquoise", "Low (< 7.0)" = "red")) +
  annotate("text",
           x = 1.5,
           y = max(log10(movies$popularity), na.rm = TRUE) * 0.97,
           label = paste0("mann-whitney\np = ", formatC(wilcox_test$p.value, format = "e", digits = 2)),
           size = 3.8, hjust = 0.5) +
  labs(title = "Popularity by Rating Group",
       x = "rating group",
       y = "log10(popularity score)") +
  theme_bw(base_size = 13) +
  theme(plot.title = element_text(face = "bold"),
        legend.position = "none")

print(p2b)

# session info for reproducibility
sessionInfo()


