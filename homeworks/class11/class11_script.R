# Pranuj Mandavia - BIOL 4200 Section 01 - Class 11 Script


library(tidyverse)

# small dataset; resting heart rate before biostats quiz

heart_rate <- c(60, 62, 64, 66, 75, 70, 72, 74, 82, 78, 80)
write.csv(heart_rate, 'hr.csv')

# step 1; visualizwe the distribution

hr_df <- data.frame(bpm = heart_rate)

ggplot(hr_df, aes(bpm)) +
  geom_density(linewidth = 4) +
  geom_vline(xintercept = 70, color = 'blue', linewidth = 4)

# get mean, stdev, length

s.mean <- mean(heart_rate)
s.sd <- sd(heart_rate)
s.length <- length(heart_rate)

# get t-value

t.student <- (s.mean - 70) / (s.sd / sqrt(s.length))
t.student

# do t-test on heart rate

t.test(heart_rate, mu = 70)


# PART 2

data(sleep)
glimpse(sleep)

# pivot wider scenario

sleep_wide <- sleep %>%
  pivot_wider(names_from = group,
              values_from = extra,
              names_prefix = 'drug_')

glimpse(sleep_wide)

# compare means of drug1 and drug2

mean(sleep_wide$drug_1)
mean(sleep_wide$drug_2)

# visualize these distributions

ggplot(sleep, aes(x = extra, fill = group)) +
  geom_density(alpha =  0.4) +
  theme_minimal()

# calculate differences between them

sleep_wide <- sleep_wide %>%
  mutate(diff = drug_2 - drug_1)

ggplot(sleep_wide, aes(diff)) +
  geom_histogram()

# do a t-test on sleep_wide dataset
# this shows that drug_2 gives 1.58 hrs more sleep than drug_1

t.test(sleep_wide$diff)

# do paired t-test instead (gives same results)

t.test(sleep_wide$drug_2, sleep_wide$drug_1, paired = TRUE)


# PART 3

lungs <- read.csv('lungs.csv')
glimpse(lungs)

# stats for each group

lungs_long <- lungs %>%
  pivot_longer(cols = c(smoking, nonsmoking),
               names_to = 'parental_status',
               values_to = 'lung_function')

glimpse(lungs_long)

ggplot(lungs_long, aes(parental_status, lung_function)) +
  geom_violin(fill = 'darkgreen')

# do t-test with equal variance

t.test(lungs$smoking, lungs$nonsmoking, var.equal = TRUE)

# t-test using lungs_long dataset (same results)
# lung_function affected by parental_status

t.test(lung_function ~ parental_status, data = lungs_long, var.equal = TRUE)

# now do t-test with unequal variance (get rid of var.equal = TRUE)

t.test(lung_function ~ parental_status, data = lungs_long)


# ON YOUR OWN

# how different is body mass between male and female penguins?

library(palmerpenguins)

gentoo <- penguins %>% 
  filter(species == 'Gentoo') %>%
  na.omit()

glimpse(gentoo)

# visualize body mass distribution

ggplot(gentoo, aes(x = body_mass_g, fill = sex)) +
  geom_density(alpha = 0.4) +
  theme_minimal() +
  labs(title = 'Body Mass Distribution of Gentoo Penguins',
       x = 'Body Mass (g)', fill = 'Sex')

# compare means by gender

gentoo %>%
  group_by(sex) %>%
  summarise(mean_mass = mean(body_mass_g),
            sd_mass = sd(body_mass_g),
            n = n())

# do a t-test using unequal variance

t.test(body_mass_g ~ sex, data = gentoo)

# do a t-test using equal variance

t.test(body_mass_g ~ sex, data = gentoo, var.equal = TRUE)

