# Load libraries ####

library(tidyverse)
library(readr)

# Helper code ####

theme1 <-
  theme_bw() +
  theme(
    panel.spacing = unit(1, "lines"),
    text = element_text(size = 8,
                        family = "serif"),
    axis.text = element_text(size = 8),
    strip.background = element_blank(),
    strip.text = element_text(size = 9),
    legend.text = element_text(size = 8),
    panel.grid = element_blank(),
    legend.key.size = unit(0.4, "cm"),
    legend.spacing = unit(0, "cm"),
    legend.title = element_text(size = 9)
  )  # for plotting

# Load data ####

# Counts
burbot_invert_counts <- read_csv("burbot_diet_invert_counts.csv")
burbot_zoop_counts <- read_csv("burbot_diet_zoop_counts.csv")

# Weights
burbot_invert_weights <- read_csv("burbot_diet_invert_weights.csv")
burbot_zoop_weights <- read_csv("burbot_diet_zoop_weights.csv")

# Data wrangling ####

## STEP ONE: Drop empty columns ####

# And change NAs to 0

# Counts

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

# Weights

burbot_invert_weights2 <-
  burbot_invert_weights |> 
  select(!where(is.logical)) |> 
  mutate(across(`Unknown`:`Worm - nematode`, 
                ~ replace_na(., 0)))


burbot_zoop_weights2 <-
  burbot_zoop_weights |> 
  select(!where(is.logical)) |> 
  mutate(across(`Unknown Zooplankton`:`Zooplankton - order Cyclopoida`, 
                ~ replace_na(., 0)))


## STEP TWO: Put counts and weights into long form ####

# Counts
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

# Weights
burbot_invert_weights_long <-
  burbot_invert_weights2 |> 
  pivot_longer(cols = `Unknown`:`Worm - nematode`,
               names_to = "taxon",
               values_to = "weight")

burbot_zoop_weights_long <- 
  burbot_zoop_weights2 |> 
  pivot_longer(cols = `Unknown Zooplankton`:`Zooplankton - order Cyclopoida`,
               names_to = "taxon",
               values_to = "weight")

## STEP THREE: Merge invert and zoop data ####

burbot_counts_long <-
  rbind(burbot_invert_counts_long,
        burbot_zoop_counts_long)

burbot_weights_long <-
  rbind(burbot_invert_weights_long,
        burbot_zoop_weights_long)

## STEP FOUR: Join in taxonomic data ####

# Load look-up table

taxon_table <- read.csv("taxon_lookup.csv")

# Make sure the right names are there and merge

# Counts

burbot_counts_long$taxon %in%
  taxon_table$taxon  # good

burbot_counts_long2 <-
  burbot_counts_long |> 
  left_join(taxon_table,
             by = "taxon")

# Weights

burbot_weights_long$taxon %in%
  taxon_table$taxon  # good

burbot_weights_long2 <-
  burbot_weights_long |> 
  left_join(taxon_table,
            by = "taxon")

## STEP FIVE: Trim, aggregate, and visualize biomass data ####

### Counts ####

unique(burbot_weights_long2$taxon)
unique(burbot_weights_long2$class)
unique(burbot_weights_long2$order)
unique(burbot_weights_long2$family)

# Drop nematodes, tapeworms, and unknowns

burbot_weights_long_trimmed <-
  burbot_weights_long2 |> 
  filter(taxon != "Unknown" &
           taxon != "Unknown invertebrate pieces" &
           taxon != "Unknown fish pieces" &
           taxon != "Other worm" &
           taxon != "Worm - tapeworm" &
           taxon != "Worm - nematode" &
           taxon != "Unknown Zooplankton")

unique(burbot_weights_long_trimmed$taxon)
unique(burbot_weights_long_trimmed$class)
unique(burbot_weights_long_trimmed$order)
unique(burbot_weights_long_trimmed$family)

# Make a summary plot by order

burbot_weights_order <- 
  burbot_weights_long_trimmed |> 
  group_by(lake, species.x, sample_ID, order) |> 
  summarize(weight = sum(weight)) |> 
  ungroup()

tiff(filename = "Burbot Diet - Biomass by Order.tiff",
     width = 18,
     height = 8,
     units = "cm",
     res = 300)

ggplot(burbot_weights_order,
       aes(x = sample_ID,
           y = weight,
           fill = order)) +
  geom_col(colour = "black",
           width = 0.75,
           linewidth = 0.2) +
  labs(x = "Sample",
       y = "Weight (g)") +
  scale_fill_viridis_d(option = "turbo",
                       name = "Order") +
  scale_y_continuous(expand = c(0, 0.05)) +
  theme1 +
  theme(axis.text.x = element_blank())

dev.off()
