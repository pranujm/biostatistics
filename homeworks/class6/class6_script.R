# Pranuj Mandavia - BIOL 4200 Section 01 - Class 6 Script

library(adklakedata)
library(tidyverse)
library(lubridate)

?adk_data 
crust <- adk_data('crustacean')

glimpse(crust)

crust$newdate <- ymd(crust$date)

plot(crust$newdate, crust$org.l) # make plot
hist(crust$org.l) # make histogram

# get the sums of all organisms per liter for Brooktrout and Squaw every year

question <- crust %>%
  filter(lake.name == 'Brooktrout' | lake.name == 'Squaw' | lake.name == 'Big Moose') %>%
  filter(Group == 'Copepod') %>%
  group_by(newdate, year, lake.name) %>%
  summarise(sum = sum(org.l)) %>%
  glimpse()

hist(question$sum) # plot these sums on a histogram

# change the width of the columns 

ggplot(question, aes(sum)) +
  geom_histogram(binwidth = 25)

# use the fill variable to see the sums of the lake.names clearer
# use the alpha variable to make graph clearer

ggplot(question, aes(sum, fill = lake.name)) +
  geom_density(alpha = 0.5)

# use the color variable to differentiate the populations

ggplot(question, aes(x = newdate, y = sum, color = lake.name)) +
  geom_point() +
  geom_smooth(method = 'lm', se = F) +
  facet_wrap(~lake.name, scale = 'free_y') +
  labs(x = 'Date Sampled', y = 'Total Copepods Per Liter') +
  theme_bw() +
  theme(legend.position = 'none')

glimpse(crust)

#-------------------------- code alone time ----------------------------------

# for this one, we are going to plot the average pH levels for the same 3 lakes
# plot the average pH levels for Brooktrout, Squaw, Big Moose

chem <- adk_data('chem')
chem$newdate <- ymd(chem$date)


# get the average pH levels for Brooktrout, Squaw, and Big Moose every year
# use the na.rm variable to remove all NULL values

chem_question <- chem %>%
  filter(lake.name == 'Brooktrout' | lake.name == 'Squaw' | lake.name == 'Big Moose') %>%
  group_by(newdate, year, lake.name) %>%
  summarise(avg_pH = mean(pH, na.rm = TRUE)) %>%
  glimpse()

# use the fill variable to see the pH of the lake.names clearer
# use the alpha variable to make the graphs clearer

ggplot(chem_question, aes(avg_pH, fill = lake.name)) +
  geom_density(alpha = 0.5)

# use the color variable to differentiate the populations

ggplot(chem_question, aes(x = newdate, y = avg_pH, color = lake.name)) +
  geom_point() +
  geom_smooth(method = 'lm', se = F) +
  facet_wrap(~lake.name, scale = 'free_y') +
  labs(x = 'Date Sampled', y = 'Average pH') +
  theme_bw() +
  theme(legend.position = 'none')

glimpse(chem)
