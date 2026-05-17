# Pranuj Mandavia - BIOL 4200 Section 01 - Class 20 Script

install.packages('FSA')
library(FSA)
library(tidyverse)

ctxt <- c(300, 130, 69)
txt1 <- removal(ctxt)
summary(txt1)

# need to get expected values
# c1 N *p
554* (0.54)

# c2
554 * (1-0.54) * (0.54)

# c3
554* (1-0.54) * (1-0.54) * (0.54)

exp <- c(299,138,63)
sum(exp)
sum(ctxt)

# proportion of fish caught each pass did not differ
# from expected values that is a good thing!

chisq.test(x = ctxt, p = exp, rescale.p = T)

# neon data example 
# https://data.neonscience.org/data-products/DP1.20107.001   

neon <- read.csv("neonfish.csv")
catch_summ <- neon %>% group_by(passNumber,scientificName) %>% summarise(total = n())

# can we estimate for each species?

catch_summ
head(catch_summ, n = 30)

# pick species that was caught every pass

bkt <- filter(catch_summ, scientificName == "Salvelinus fontinalis")

bkt_est <- removal(catch = bkt$total)

summary(bkt_est)


# provide loop code for students?

alldat <- data.frame()

# get an error if fish were only caught in one pass need ot omit that

for (i in unique(catch_summ$scientificName)) {
  
try(
  {
    # Function that might cause an error
    one_fish <- filter(catch_summ, scientificName == i)
    
    n_passes <- paste(unique(one_fish$passNumber), collapse = ",")
    # need a way to skip fish wiht only one catch value
    # what about fish caught in pass 1 and 3?
    fish_est <- removal(catch = one_fish$total)
    estimate <- data.frame(summary(fish_est))
    estimate$scientificName <- i 
    estimate$passes <- n_passes
    alldat <- rbind(alldat, estimate)

    
  },
  silent = TRUE)
}

alldat

ggplot(geom_point(aes(x = pass, y = ctxt), size = 5) +
       geom_smooth(aes(x = pass, y = ctxt), color = 'red') +
       theme_classic(base_size = 20) +
       ylab('Fish Caught') +
       xlab('Pass Number') +
       ylim(0, 300)

