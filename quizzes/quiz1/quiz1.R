# install palmerpenguins package (4pts)

install.packages('palmerpenguins')


# Call for palmer penguin library (4pts)

library(palmerpenguins)
?palmerpenguins

# run this code

peng <- penguins %>% 
  na.omit()


# what is the value in the 5th column, 2nd row? (4pts)

peng[2, 5] # the value is 186


# what type of data is the species stored as? (8pts)

class(peng$species) # data type is factor


# make a new data frame called adelie  
# with only the adelie species present (5pts)

adelie <- peng %>% 
  filter(species == "Adelie") 

adelie 


# make a new data frame called peng2 from the adelie dataset with 
# only the year, bill length and body mass data retained (5pts)

peng2 <- adelie %>% 
  select(year, bill_length_mm, body_mass_g)

peng2 


# add a column called body.index to peng2 that divides 
# the bill length by body mass (5pts)

peng2 <- peng2 %>% 
  mutate(body.index = bill_length_mm / body_mass_g) 

peng2


# what is the mean of the body.index for each year of the study? (5pts)

peng2 %>% 
  group_by(year) %>% 
  summarise(mean_body_index = mean(body.index))


# make a histogram of the body.index created from the peng2 data (6pts)

hist_data <- hist(peng2$body.index)
hist_data 

hist_data$counts # get actual values for the graph


# write a figure caption and results statement for this graph

# Figure Caption:

  # Frequency distribution of body index (bill length to body mass ratio) for Adelie penguins
  # sampled in the Palmer Archipelago, Antarctica across the years (2007-2009).
  
# Results Statement:

  # The body index for Adelie penguins exhibited an approximately normal distribution 
  # with a peak frequency of 31 individuals at a body index of approximately 0.010 mm/g. 
  # The distribution ranged from 0.008 to 0.013 mm/g, with the majority of observations
  # falling between 0.010 and 0.011 mm/g. The distribution suggests that some individuals 
  # have relatively longer bills compared to their body mass.
  
