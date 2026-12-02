#Set working directory
#Load packages
library(readxl)
library(dplyr)
library(ggplot2)
Shark <- read_excel("~/Desktop/Master of Marine Biology /Marine Conservation/Shark Attack.xlsx")


names(Shark)

#Removing unnecessary columns 
CD <- Shark %>%
  select(-Object.of.bite , -Fish.speared ,-Shark.captured, -Clothing.coverage, -Direction.first.strike, 
         -Basis.for.length, -Wind.condition, -Depth.of.incident.m, -Fin.colour, -Total.water.depth.m, -Spring.or.neap.tide,
         -People <3m , -Victim.aware.of.shark, -Present.at.time.of.bite)



CD <- Shark %>%
  select(
    -Object.of.bite,
    -Shark.captured,
    -Clothing.coverage,
    -Direction.first.strike,
    -Basis.for.length,
    -Wind.condition,
    -Depth.of.incident.m,
    -Fin.colour,
    -Total.water.depth.m,
    -Spring.or.neap.tide,
    -`People <3m`,
    -Victim.aware.of.shark,
    -Present.at.time.of.bite,
    -Spring.or.neap.tide,
    -Weather.condition,
    -Victim.clothing,
    -Shark.identification.source,
    -Commercial.dive.activity,
    -Shark.captured,
    -Dominant.clothing.colour,
    -Other.clothing.colour,
    -Clothing.pattern,
    
  )


CD <- CD %>% 
  filter(Incident.year >= 2020, Incident.year <= 2025)

names(CD)

CD <- CD %>%
  select(
    -`Fish.speared?`,
    -Tidal.cycle,
    -Diversionary.action.taken,
    -Diversionary.action.outcome,
    -`Air.temperature.°C`,
    -Victim.age,
    -Data.source,
    -`Water.temperature.°C`,
    -Victim.activity,
    -Shark.behaviour
  )

#Creating a table for injuries
table(CD$Victim.injury, useNA = "ifany")


shark_attack <- CD %>%
  count(
    Incident.year,
    Shark.common.name,
    Victim.injury,
    name = "Attacks"
  )

head(shark_attack)






ggplot(shark_attack,aes(x=Incident.year, 
                        y= Attacks,
                        fill = Victim.injury)) +
  geom_col(position = "dodge") +
  facet_wrap(~Shark.common.name) +
  labs(
    title = "Shark Incidents by Species and Injury Severity",
    x = "Year",
    y = "Number of Incidents",
    fill = "Injury Severity"
  ) +
  theme_minimal() +
  theme(
    strip.text.x = element_text(size=4)
  )









