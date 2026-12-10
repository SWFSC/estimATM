# Compute CPS sample sizes
library(tidyverse)
library(here)

# Load trawl data
load("C:/KLS/CODE/Github/estimATM/2606RL/Data/Trawl/trawl_data_formatted.Rdata")

# Load seine data
load("C:/KLS/CODE/Github/estimATM/2606RL/Data/Seine/seine_data_formatted.Rdata")

# Read stock breaks
stock.breaks <- read_csv(here("Data/stock-breaks-all.csv")) %>% 
  mutate(cruise = as.character(cruise))

# Define CPS species
cps.spp <- c("Clupea pallasii","Engraulis mordax","Sardinops sagax", 
             "Scomber japonicus","Trachurus symmetricus")

# Compute clusters for trawl catches
haul <- haul.all %>% 
  # Remove bad or aborted hauls
  filter(!is.na(equilibriumTime), !is.na(haulBackTime)) %>% 
  group_by(cruise) %>% 
  # Compute trawl clusters
  mutate(cluster = cumsum(c(0, diff(equilibriumTime, units = "hours")) > 12) + 1)

# Prepare sets; create a key for identifying unique sets
sets <- sets.all %>% 
  filter(!ship == "LB") %>% 
  mutate(key = paste(ship, date, set))

# Add clusters to catch data
catch <- catch.all %>% 
  left_join(select(haul, cruise, ship, haul, cluster, 
                   lat = startLatDecimal,
                   long = startLongDecimal)) %>% 
  left_join(select(spp.codes, species, scientificName)) %>% 
  left_join(stock.breaks) %>% 
  filter(scientificName %in% cps.spp) %>% 
  # Assign catches to stocks
  mutate(stock = case_when(
    scientificName == "Sardinops sagax"  & lat >= lat.break ~ "Northern",
    scientificName == "Sardinops sagax"  & lat <  lat.break ~ "Southern",
    scientificName == "Sardinops sagax"  & is.na(lat) ~ "Northern",
    scientificName == "Sardinops sagax"  & is.na(lat.break) ~ "Northern",
    scientificName == "Engraulis mordax" & lat >= 40.5 ~ "Northern",
    scientificName == "Engraulis mordax" & lat <  40.5 ~ "Central",
    TRUE ~ "All"))

filter(catch, scientificName == "Sardinops sagax", cruise == 202506) %>% 
  group_by(stock, cluster) %>% 
  summarize(totalWeight = sum(totalWeight))

filter(set.catch, scientificName == "Sardinops sagax", cruise == 202506) %>% 
  group_by(stock) %>% 
  tally()

set.catch <- set.catch.all %>% 
  mutate(key = paste(ship, date, set)) %>% 
  mutate(year = year(mdy(date))) %>% 
  filter(year >= 2019) %>% 
  left_join(select(sets, key,
                   lat, long)) %>% 
  left_join(select(spp.codes, species, scientificName)) %>% 
  left_join(stock.breaks) %>% 
  filter(scientificName %in% cps.spp) %>% 
  # Assign catches to stocks
  mutate(stock = case_when(
    scientificName == "Sardinops sagax"  & lat >= lat.break ~ "Northern",
    scientificName == "Sardinops sagax"  & lat <  lat.break ~ "Southern",
    scientificName == "Sardinops sagax"  & is.na(lat) ~ "Northern",
    scientificName == "Sardinops sagax"  & is.na(lat.break) ~ "Northern",
    scientificName == "Engraulis mordax" & lat >= 40.5 ~ "Northern",
    scientificName == "Engraulis mordax" & lat <  40.5 ~ "Central",
    TRUE ~ "All"))

# Compute positive trawl clusters per survey and species
samples.trawl <- catch %>% 
  filter(!is.na(totalWeight)) %>% 
  group_by(cruise, scientificName, stock, cluster) %>% 
  summarise(totalWeight = sum(totalWeight)) %>% 
  tally(name = "samples.trawl") %>% 
  arrange(scientificName, stock, cruise)

# Compute positive seine sets per survey and species
samples.seine <- set.catch %>% 
  filter(!is.na(totalNum)) %>% 
  group_by(cruise, scientificName, stock) %>% 
  tally(name = "samples.seine") %>% 
  arrange(scientificName, stock, cruise)

# Combine sample sizes
samples.all <- samples.trawl %>% 
  left_join(samples.seine) %>%
  mutate(across(everything(), ~replace_na(.x, 0))) %>% 
  mutate(samples.total = samples.trawl + samples.seine) %>% 
  arrange(scientificName, desc(stock), cruise) %>% 
  mutate(year = as.numeric(substr(cruise, 1, 4)))

write_csv(samples.all, file = here("Output/sample_sizes_all.csv"))
