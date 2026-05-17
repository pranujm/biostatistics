# Pranuj Mandavia - BIOL 4200 Section 01 - Class 4 Script

install.packages('tidyverse') 
library(tidyverse) 

# create a data frame of the csv file so we can access the data inside of it
# this dataset contains info about netflix movies and TV shows
# it also contains details such as title, type (movie or show), release year, 
# duration, country, rating, description, date it was added, and more

netflix_titles <- read.csv('netflix_titles.csv')

# view structure of the data
str(netflix_titles)

# view the first five rows
head(netflix_titles)

# view the last five rows
tail(netflix_titles)

# view all column names
colnames(netflix_titles)


#---------------------------- FILTER & SELECT -----------------------------#


# we can use the filter() method to look for movies only 
movies_only <- filter(netflix_titles, type == 'Movie')
movies_only

# we can also use the select() method to only get the titles of these movies
movie_titles_only <- select(filter(netflix_titles, type == 'Movie'), title)
movie_titles_only

# let's do the same select and filter method for TV shows
shows_only <- filter(netflix_titles, type == 'TV Show')
shows_only

# get only the titles of the shows
show_titles_only <- select(filter(netflix_titles, type == 'TV Show'), title)
show_titles_only

# now let's filter for all titles added in 2020 or later
# we can also select only the titles and release years
recent_content <- select(filter(netflix_titles, release_year >= 2020), title, release_year)
recent_content 

# let's filter for TV shows rated TV-MA with only titles and ratings
mature_shows <- select(filter(netflix_titles, type == 'TV Show', rating == 'TV-MA'), title, rating)
mature_shows

# let's get only the descriptions and ratings of each movie
content_desc <- select(filter(netflix_titles, type == 'Movie'), title, description)
content_desc


#------------------------------- MUTATE ----------------------------------#


# with the mutate() method, we can create new columns and update old ones
# let's create a new column for how long each title has been out since it's release
# this column will be called content_age

netflix_titles_age <- mutate(netflix_titles, content_age = 2026 - release_year)
netflix_titles_age

# now let's create a column indicating if content is recent (2020 or later)
# the ifelse condition states that if the release_year is 2020 or later, then the content is recent
# if the release_year is before 2020, then the content is older

netflix_titles_recent <- mutate(netflix_titles, is_recent = ifelse(release_year >= 2020, "Recent", "Older"))
netflix_titles_recent
