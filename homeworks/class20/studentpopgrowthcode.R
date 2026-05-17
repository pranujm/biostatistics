#scripts
#Multispecies Logistic Population Growth Simulations
#October 28, 2014
#By Stephen B. Heard
#Non-commercial use permitted

library(tidyverse)

# part one logistic growth one species
# parameters r=0.03, k = 300, 
#number of generations (how long to estimate) = 500, initial population size = 20


#Set number of generations to plot
PlotGen <-500

###Set parameters for Competitors 1 and 2 and Predator###

# set initial population sizes
Comp10 <- 20


#Set r
r1 <- .03


#Set K
K1 <- 300





###Run simulation###

# initialize vector to hold results 
Comp1PopSize <- Comp10 


# create variable to hold the current population size
Comp1PopNow <- Comp10 



# calculate population sizes and append to popsize
for(i in 1:PlotGen) { 
  Comp1PopNow <- Comp1PopNow + Comp1PopNow*r1*(1-Comp1PopNow/K1)    #discrete logistic
  if (Comp1PopNow < 0) {Comp1PopNow <- 0}
  Comp1PopSize <- c(Comp1PopSize,Comp1PopNow)                #add results to vectors
  
}

###Plot results###

tvals <- 1:PlotGen #create a vector of time values equal to length of results vector

all_df <- as.data.frame(Comp1PopSize)
all_df$tvals <- seq_along(all_df$Comp1PopSize)

library(data.table)
long <- melt(setDT(all_df), id.vars = c("tvals"), variable.name = "Species")

ggplot(data = long, aes(x=tvals, y = value, color = Species))+
  geom_point()+
  ylab("Population Size")+
  scale_color_manual(values= c("red", "blue", "black"))+
  theme_classic()

# when do we reach carrying capacity?



#***********************************************
# lets add a second competitor species 

library(tidyverse)

# part one logistic growth one species
# species 1 parameters r=0.03, k = 300, beta = 0.9
# species 2 parameters r = 0.03, k = 500, alpha = 0.9 
#Set competition coefficients same competition for now
alpha <- 0.9   #effect of B on A
beta <- 0.9    #effect of A on B

#number of generations (how long to estimate) = 500, initial population size = 20


#Set number of generations to plot
PlotGen <-500

###Set parameters for Competitors 1 and 2 and Predator###

# set initial population sizes (start wiht same pop size)
Comp10 <- 20
Comp20 <- 20


#Set r (start with the same)
r1 <- .03
r2 <- .03


#Set K 
K1 <- 300
K2 <- 500




###Run simulation###

# initialize vector to hold results 
Comp1PopSize <- Comp10 
Comp2PopSize <- Comp20

# create variable to hold the current population size
Comp1PopNow <- Comp10 
Comp2PopNow <- Comp20 


# calculate population sizes and append to popsize
for(i in 1:PlotGen) { 
  # implement competition for Competitor 1
  Comp1PopNow <- Comp1PopNow + Comp1PopNow*r1*(1-Comp1PopNow/K1 - alpha*Comp2PopNow/K1)    #discrete logistic
      #discrete logistic
  if (Comp1PopNow < 0) {Comp1PopNow <- 0}
  Comp1PopSize <- c(Comp1PopSize,Comp1PopNow)                #add results to vectors
  
  # implement competition for Competitor 2
  Comp2PopNow <- Comp2PopNow + Comp2PopNow*r2*(1-Comp2PopNow/K2 - beta*Comp1PopNow/K2)    #discrete logistic
  if (Comp2PopNow < 0) {Comp2PopNow <- 0}
  
  Comp2PopSize <- c(Comp2PopSize,Comp2PopNow) 
}

###Plot results###

tvals <- 1:PlotGen #create a vector of time values equal to length of results vector

all_df <- as.data.frame(cbind(Comp1PopSize, Comp2PopSize))
all_df$tvals <- seq_along(all_df$Comp1PopSize)

library(data.table)
long <- melt(setDT(all_df), id.vars = c("tvals"), variable.name = "Species")

ggplot(data = long, aes(x=tvals, y = value, color = Species))+
  geom_point()+
  ylab("Population Size")+
  scale_color_manual(values= c("red", "blue", "black"))+
  theme_classic()



# lets change competition coefficients

library(tidyverse)

# part one logistic growth one species
# species 1 parameters r=0.03, k = 300, beta = 0.9
# species 2 parameters r = 0.03, k = 500, alpha = 0.9 
#Set competition coefficients same competition for now
alpha <- 0.3   #effect of 2 on 1
beta <- 0.9    #effect of 1 on 2

#number of generations (how long to estimate) = 500, initial population size = 20


#Set number of generations to plot
PlotGen <-500

###Set parameters for Competitors 1 and 2 and Predator###

# set initial population sizes (start wiht same pop size)
Comp10 <- 20
Comp20 <- 20


#Set r (start with the same)
r1 <- .03
r2 <- .03


#Set K 
K1 <- 300
K2 <- 500




###Run simulation###

# initialize vector to hold results 
Comp1PopSize <- Comp10 
Comp2PopSize <- Comp20

# create variable to hold the current population size
Comp1PopNow <- Comp10 
Comp2PopNow <- Comp20 


# calculate population sizes and append to popsize
for(i in 1:PlotGen) { 
  # implement competition for Competitor 1
  Comp1PopNow <- Comp1PopNow + Comp1PopNow*r1*(1-Comp1PopNow/K1 - alpha*Comp2PopNow/K1)    #discrete logistic
  #discrete logistic
  if (Comp1PopNow < 0) {Comp1PopNow <- 0}
  Comp1PopSize <- c(Comp1PopSize,Comp1PopNow)                #add results to vectors
  
  # implement competition for Competitor 2
  Comp2PopNow <- Comp2PopNow + Comp2PopNow*r2*(1-Comp2PopNow/K2 - beta*Comp1PopNow/K2)    #discrete logistic
  if (Comp2PopNow < 0) {Comp2PopNow <- 0}
  
  Comp2PopSize <- c(Comp2PopSize,Comp2PopNow) 
}

###Plot results###

tvals <- 1:PlotGen #create a vector of time values equal to length of results vector

all_df <- as.data.frame(cbind(Comp1PopSize, Comp2PopSize))
all_df$tvals <- seq_along(all_df$Comp1PopSize)

library(data.table)
long <- melt(setDT(all_df), id.vars = c("tvals"), variable.name = "Species")

ggplot(data = long, aes(x=tvals, y = value, color = Species))+
  geom_point()+
  ylab("Population Size")+
  scale_color_manual(values= c("red", "blue", "black"))+
  theme_classic()


# now let's add a predator....
#Set number of generations to plot
PlotGen <-4000

###Set parameters for Competitors 1 and 2 and Predator###

# set initial population sizes
Comp10 <- 10
Comp20 <- 5
Pred0 <- 2

#Set r
r1 <- .01
r2 <- .01

#Set K
K1 <- 500
K2 <- 300

#Set competition coefficients
alpha <- 0.9   #effect of 2 on 1
beta <- 0.9    #effect of 1 on 2

#Set predator-prey parameters
PredEff <- 0.001   #parameter "a" in the Lotka-Volterra predator-prey model
PredConv <- 0.5  #parameter "f" in the Lotka-Volterra predator-prey model conversion factor for how
# predator takes energy from prey and how predator population grows 
PredStarve <- 0.01  #parameter "q" in the Lotka-Volterra predator-prey model affects starvation of predator
PredPref <- 0.5   #predator's preference: from 0 (eats only 1) to 0.5 (eats 1, 2 equally) to 1 (eats only 2)

###Run simulation###

# initialize vector to hold results 
Comp1PopSize <- Comp10 
Comp2PopSize <- Comp20
PredPopSize <- Pred0

# create variable to hold the current population size
Comp1PopNow <- Comp10 
Comp2PopNow <- Comp20
PredPopNow <- Pred0

# calculate a pair of predation preference adjustments based on PredPref
PredPref1 <- 1 - PredPref
PredPref2 <- PredPref

# calculate population sizes and append to popsize
for(i in 1:PlotGen) { 
  # implement competition for Competitor 1
  Comp1PopNow <- Comp1PopNow + Comp1PopNow*r1*(1-Comp1PopNow/K1 - alpha*Comp2PopNow/K1)    #discrete logistic
  if (Comp1PopNow < 0) {Comp1PopNow <- 0}
  
  # implement predation losses for Competitor 1
  PredEats1 <- PredPref1*PredEff*Comp1PopNow*PredPopNow
  Comp1PopNow <- Comp1PopNow - PredEats1
  if (Comp1PopNow < 0) {Comp1PopNow <- 0}
  
  # implement competition for Competitor 2
  Comp2PopNow <- Comp2PopNow + Comp2PopNow*r2*(1-Comp2PopNow/K2 - beta*Comp1PopNow/K2)    #discrete logistic
  if (Comp2PopNow < 0) {Comp2PopNow <- 0}
  
  # implement predation losses for Competitor 2
  PredEats2 <- PredPref2*PredEff*Comp2PopNow*PredPopNow
  Comp2PopNow <- Comp2PopNow - PredEats2
  if (Comp2PopNow < 0) {Comp2PopNow <- 0}
  
  # implement predator population growth
  PredPopNow <-PredPopNow + PredConv*(PredEats1 + PredEats2) - PredStarve*PredPopNow
  if (PredPopNow < 0) {PredPopNow <- 0}
  
  Comp1PopSize <- c(Comp1PopSize,Comp1PopNow)                #add results to vectors
  Comp2PopSize <- c(Comp2PopSize,Comp2PopNow)                
  PredPopSize <- c(PredPopSize,PredPopNow)
}

###Plot results###
#find maximum value for y axis

tvals <- 1:PlotGen #create a vector of time values equal to length of results vector





all_df <- as.data.frame(cbind(Comp1PopSize, Comp2PopSize, PredPopSize))
all_df$tvals <- seq_along(all_df$Comp1PopSize)

library(data.table)
long <- melt(setDT(all_df), id.vars = c("tvals"), variable.name = "Species")

ggplot(data = long, aes(x=tvals, y = value, color = Species))+
  geom_point()+
  ylab("Population Size")+
  scale_color_manual(values= c("red", "blue", "black"))+
  theme_classic()

# create new script for your in class activity 



library(data.table)

neonfish <- read.csv("neonfish.csv")
glimpse(neonfish)

# species present at hopb
neonfish %>% count(scientificName, sort = TRUE)


# part b: 4-panel simulation comparison matching the assignment image
# each panel uses the predator and 2 competitor lotka-volterra model
# with different parameters to produce the 4 ecological outcomes shown

# helper function: run one simulation and return a long-format data frame
run_sim <- function(PlotGen, Comp10, Comp20, Pred0,
                    r1, r2, K1, K2,
                    alpha, beta,
                    PredEff, PredConv, PredStarve, PredPref,
                    label) {
  
  Comp1PopNow <- Comp10; Comp2PopNow <- Comp20; PredPopNow <- Pred0
  Comp1PopSize <- Comp10; Comp2PopSize <- Comp20; PredPopSize <- Pred0
  
  PredPref1 <- 1 - PredPref
  PredPref2 <- PredPref
  
  for (i in 1:PlotGen) {
    Comp1PopNow <- Comp1PopNow + Comp1PopNow * r1 * (1 - Comp1PopNow/K1 - alpha * Comp2PopNow/K1)
    if (Comp1PopNow < 0) Comp1PopNow <- 0
    
    PredEats1 <- PredPref1 * PredEff * Comp1PopNow * PredPopNow
    Comp1PopNow <- Comp1PopNow - PredEats1
    if (Comp1PopNow < 0) Comp1PopNow <- 0
    
    Comp2PopNow <- Comp2PopNow + Comp2PopNow * r2 * (1 - Comp2PopNow/K2 - beta * Comp1PopNow/K2)
    if (Comp2PopNow < 0) Comp2PopNow <- 0
    
    PredEats2 <- PredPref2 * PredEff * Comp2PopNow * PredPopNow
    Comp2PopNow <- Comp2PopNow - PredEats2
    if (Comp2PopNow < 0) Comp2PopNow <- 0
    
    PredPopNow <- PredPopNow + PredConv * (PredEats1 + PredEats2) - PredStarve * PredPopNow
    if (PredPopNow < 0) PredPopNow <- 0
    
    Comp1PopSize <- c(Comp1PopSize, Comp1PopNow)
    Comp2PopSize <- c(Comp2PopSize, Comp2PopNow)
    PredPopSize  <- c(PredPopSize, PredPopNow)
  }
  
  all_df <- data.frame(Comp1PopSize, Comp2PopSize, PredPopSize)
  all_df$tvals <- seq_len(nrow(all_df))
  long <- melt(setDT(all_df), id.vars = "tvals", variable.name = "Species")
  long$panel <- label
  return(long)
}

# panel 1: initial model
# equal competition, equal predator preference, all three species oscillate
p1 <- run_sim(
  PlotGen = 4000,
  Comp10 = 10, Comp20 = 5, Pred0 = 2,
  r1 = 0.01, r2 = 0.01,
  K1 = 500, K2 = 300,
  alpha = 0.9, beta = 0.9,
  PredEff = 0.001, PredConv = 0.5, PredStarve = 0.01,
  PredPref = 0.5,
  label = "Initial Model"
)

# panel 2: species 2 out-competes species 1
# species 1 suffers heavy competition from species 2 and predator prefers species 1
# species 1 declines to near 0, species 2 and predator persist
p2 <- run_sim(
  PlotGen = 4000,
  Comp10 = 10, Comp20 = 5, Pred0 = 2,
  r1 = 0.01, r2 = 0.01,
  K1 = 500, K2 = 300,
  alpha = 0.9, beta = 0.3,          # species 2 has weak competition from species 1
  PredEff = 0.001, PredConv = 0.5, PredStarve = 0.01,
  PredPref = 0.1,                   # predator strongly prefers species 1
  label = "Species 2 Out competes species 1"
)

# panel 3: species 2 out-survives species 1
# predator heavily prefers species 1, driving it to extinction
# species 2 stabilizes at a steady state with the predator
p3 <- run_sim(
  PlotGen = 4000,
  Comp10 = 10, Comp20 = 5, Pred0 = 2,
  r1 = 0.01, r2 = 0.01,
  K1 = 500, K2 = 300,
  alpha = 0.9, beta = 0.9,
  PredEff = 0.002, PredConv = 0.6, PredStarve = 0.01,
  PredPref = 0.05,                  # predator almost exclusively eats species 1
  label = "Species 2 Out survives species 1"
)

# panel 4: species 1 and 2 same population number
# equal parameters and equal predator preference
# both prey species cycle in synchrony with the predator
p4 <- run_sim(
  PlotGen = 4000,
  Comp10 = 10, Comp20 = 10, Pred0 = 2,  # same starting population
  r1 = 0.01, r2 = 0.01,
  K1 = 500, K2 = 500,                   # same K
  alpha = 0.5, beta = 0.5,              # symmetric mild competition
  PredEff = 0.001, PredConv = 0.5, PredStarve = 0.01,
  PredPref = 0.5,                       # predator eats both equally
  label = "Species 1 & 2 same pop #"
)

# combine all panels and plot

all_panels <- rbind(p1, p2, p3, p4)

# fix panel order to match the image
all_panels$panel <- factor(all_panels$panel, levels = c(
  "Initial Model",
  "Species 2 Out competes species 1",
  "Species 2 Out survives species 1",
  "Species 1 & 2 same pop #"
))

ggplot(data = all_panels, aes(x = tvals, y = value, color = Species)) +
  geom_point(size = 0.3, alpha = 0.6) +
  facet_wrap(~ panel, ncol = 2, scales = "free_y") +
  ylab("Population Size") +
  xlab("tvals") +
  scale_color_manual(values = c("Comp1PopSize" = "red",
                                "Comp2PopSize" = "blue",
                                "PredPopSize"  = "black")) +
  theme_classic() +
  theme(
    strip.text       = element_text(face = "bold", size = 11),
    legend.position  = "right",
    plot.title       = element_text(face = "bold", hjust = 0.5)
  ) +
  ggtitle("Multispecies Logistic Population Growth: 4-Scenario Comparison")


