# Load libraries ####

library(tidyverse)
library(readr)

# Load data ####

burbot_vials <- read_csv("burbot_diet_vials.csv")
burbot_invert_counts <- read_csv("burbot_diet_invert_counts.csv")
burbot_zoop_counts <- read_csv("burbot_diet_zoop_counts.csv")

# Data wrangling ####

## STEP ONE: Drop empty columns ####

# And change NAs to 0

burbot_invert_counts2 <-
  burbot_invert_counts |> 
  select(!where(is.logical)) |> 
  mutate(across(`Unknown fish pieces`:`Worm - nematode`, 
                ~ replace_na(., 0)))


burbot_zoop_counts2 <-
  burbot_zoop_counts |> 
  select(!where(is.logical)) |> 
  mutate(across(`Unknown Zooplankton`:`Zooplankton - order Cyclopoida`, 
                ~ replace_na(., 0)))


## STEP TWO: Put counts into long form ####

burbot_invert_counts_long <-
  burbot_invert_counts2 |> 
  pivot_longer(cols = `Unknown fish pieces`:`Worm - nematode`,
               names_to = "taxon",
               values_to = "count")

burbot_zoop_counts_long <- 
  burbot_zoop_counts2 |> 
  pivot_longer(cols = `Unknown Zooplankton`:`Zooplankton - order Cyclopoida`,
               names_to = "taxon",
               values_to = "count")

## STEP THREE: Merge count data ####

burbot_counts_long <-
  rbind(burbot_invert_counts_long,
        burbot_zoop_counts_long)

## STEP FOUR: Join vial data to counts ####

# First, need to check that names match

# These are the vial taxon names not in the count data

unique((burbot_vials |> 
  mutate(name_check = 
           burbot_vials$prey_type %in% burbot_counts_long$taxon) |> 
  filter(name_check == FALSE))$prey_type)

# Compare with the taxon names from the count data

unique(burbot_counts_long$taxon)
