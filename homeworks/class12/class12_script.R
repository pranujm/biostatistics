# Pranuj Mandavia - BIOL 4200 Section 01 - Class 12 Script


# install psych and car packages

install.packages('psych')
install.packages('car')

library(tidyverse)
library(psych)
library(car)
library(palmerpenguins)

# glimpse at penguins dataframe

glimpse(penguins) 

# filter dataset, drop NA values

pg <- penguins %>% 
  filter(species %in% c('Adelie', 'Chinstrap')) %>%
  select(species, body_mass_g) %>%
  drop_na()

glimpse(pg)
levels(pg$species)

# drop unused levels

pg$species <- droplevels(pg$species) 
glimpse(pg)
levels(pg$species)

# plot pg dataframe

ggplot(pg, aes(body_mass_g, fill = species)) +
  geom_density(alpha = 0.25)

# do levene test on pg dataframe

leveneTest(body_mass_g ~ species, data = pg)

# plot pg dataset faceted by species

ggplot(pg, aes(body_mass_g, fill = species)) + 
  geom_density() +
  facet_wrap(~species)

# do shapiro tests on pg dataframe

shapiro.test(pg$body_mass_g[pg$species == 'Adelie'])
shapiro.test(pg$body_mass_g[pg$species == 'Chinstrap'])

# get stats on pg dataframe

describe(pg$body_mass_g[pg$species == 'Adelie'])
describe(pg$body_mass_g[pg$species == 'Chinstrap'])

# plot pg dataframe using histogram

ggplot(pg, aes(x = body_mass_g, fill = species)) +
  geom_histogram(binwidth = 100,
                 alpha = 0.6,
                 position = 'identity') +
  facet_wrap(~species) +
  theme_minimal()

# plot pg dataframe using boxplot

ggplot(pg, aes(x = species, y = body_mass_g, fill = species)) +
  geom_boxplot(alpha = 0.6) +
  theme_minimal()

# plot pg dataframe using Q-Q plot

ggplot(pg, aes(sample = body_mass_g)) +
  stat_qq() +
  stat_qq_line(col = 'pink', linewidth = 2) +
  facet_wrap(~species) +
  theme_minimal()

# plot outlier values

chin <- pg %>% filter(species == 'Chinstrap')
ad <- pg %>% filter(species == 'Adelie')

chin_outlier_vals <- boxplot(chin$body_mass_g, plot = TRUE)$out
chin_outlier_vals

ad_outlier_vals <- boxplot(ad$body_mass_g, plot = TRUE)$out
ad_outlier_vals

# build fences using IQR method

Q1 <- quantile(chin$body_mass_g, 0.25)
Q3 <- quantile(chin$body_mass_g, 0.75)
IQR_val <- IQR(chin$body_mass_g)

low_fence <- Q1 - 1.5 * IQR_val
high_fence <- Q3 + 1.5 * IQR_val

# add fences to dataframe

chin_clean <- chin %>% 
  filter(body_mass_g >= low_fence & body_mass_g <= high_fence)

# 2 extra rows in chin dataset

nrow(chin) - nrow(chin_clean) 

# check fr normality in chin_clean dataframe

shapiro.test(chin_clean$body_mass_g)
shapiro.test(ad$body_mass_g)

# rebuild dataframe

rebuild <- rbind(ad, chin_clean)

# do levene test using rebuild dataframe

leveneTest(body_mass_g ~ species, data = rebuild)

# take log of body_mass_g from rebuild to achieve normality

pg_log <- rebuild %>%
  mutate(log_mass = log(body_mass_g))

# plot histogram using pg_log dataframe

hist(pg_log$log_mass)  

# do shapiro tests on dataframe for each species

shapiro.test(pg_log$log_mass[pg_log$species == 'Adelie'])
shapiro.test(pg_log$log_mass[pg_log$species == 'Chinstrap'])

# run t-tests on rebuild dataframe with equal variance = 1

t.test(body_mass_g ~ species, data = rebuild, var.equal = 1)

# plot rebuild dataframe

ggplot(rebuild, aes(body_mass_g, fill = species)) +
  geom_density(alpha = 0.1)

# run t-test on pg_log dataframe

t.test(log_mass ~ species, data = pg_log)

# run levene test on pg_log dataframe

leveneTest(log_mass ~ species, data = pg_log)
