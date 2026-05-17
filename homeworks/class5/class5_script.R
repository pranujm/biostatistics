# Pranuj Mandavia - BIOL 4200 Section 01 - Class 5 Script

library(adklakedata)
library(tidyverse) # dyplr, tidyr, ggplot2
library(lubridate) # for working with dates


# take a look at the dataset

adk_data
crust <- adk_data('crustacean') %>%
  glimpse()

summary(crust)

# let's try fixing the date column in the dataset

crust$test <- as.Date(crust$date)
class(crust$test)

# set both of these columns in crust to NULL

crust$test <- NULL
crust$ymd <- NULL

# let's fix the dates using the lubridate function
# this works because we set the columns to NULL

crust$ymd <- ymd(crust$date)
class(crust$date)
glimpse(crust)

# use lubridate to extract the year from the date

crust$year <- year(crust$date) 
class(crust$year)

# analyze data using group_by and summarise
# get average milligrams of wet weight per liter

ann_avg <- crust %>%
  group_by(lake.name) %>%
  summarise(avg = mean(mgWW.l)) %>%
  glimpse()


# get standard deviation and sum of milligrams if wet weight per liter

ann_avg <- crust %>%
  group_by(lake.name, year) %>%
  summarise(avg = mean(mgWW.l),
            stdev = sd(mgWW.l),
            sum = sum(mgWW.l),
            n = n()) 

glimpse(ann_avg)


# filter by all lakes with the names brooktrout or jockeybush
# filter out all of those zeros in org.l and mgWW.l
# only select the lake.name, date, and mgWW.l rows

brooktrout.jockeybush <- crust %>%
  filter(lake.name == 'Brooktrout' | lake.name == 'jockeybush') %>%
  filter(mgWW.l > 0) %>%
  select(lake.name, date, mgWW.l) %>%
  glimpse()

write.csv(brooktrout.jockeybush, 
          'btl.jb.filtered.csv',
          row.names = FALSE)


# pivot this data wider so we can understand it better

avg_simple <- crust %>%
  group_by(lake.name, year) %>%
  summarise(sum = sum(mgWW.l)) 

avg_simple

avg_wide <- avg_simple %>%
  pivot_wider(names_from = year,
              values_from = sum)

head(avg_wide)


# now pivot it long

avg_long <- avg_wide %>%
  pivot_longer(cols = -lake.name,
               names_to = 'year',
               values_to = 'sum')

head(avg_long)

class(avg_long$year)  
avg_long$year <- as.numeric(avg_long$year)

# now try using pivot_wide and pivot_long on your own
# figure out if this data set is wide or long and switch it to the other one

chem <- adk_data('chem') %>%
  glimpse()

# change date to integer class

chem$year <- as.Date(chem$year)
class(chem$year)

chem$year <- NULL
chem$PERMANENT_ID <- NULL

glimpse(chem)


# since chem is wide, let's use pivot_longer

chem.cool <- chem %>%
  select(lake.name, date, DOC)

chem.long <- chem.cool %>%
  pivot_longer(cols = -c(SO4_minus2, NO3_minus, CL, Fluor, ANC.ueq.L, DIC, DOC, 
                        Si0O, Calcium, Kg, Sodium, Potassium, NH4_plus, AL_TD.ug.L,
                        AL_TM.ug.L, AL_OM.ug.L, AL_IM.ug.L, pH, Color.PtCo, conduct.us.cm),
              names_to = 'chemical',
              values_to = 'concentration')

head(chem.long)
