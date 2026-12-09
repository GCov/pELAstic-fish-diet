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
WS_invert_counts <- read_csv("WS_diet_invert_counts.csv")
WS_zoop_counts <- read_csv("WS_diet_zoop_counts.csv")

# Weights
WS_invert_weights <- read_csv("WS_diet_invert_weights.csv")
WS_zoop_weights <- read_csv("WS_diet_zoop_weights.csv")

# Data wrangling ####

## STEP ONE: Drop empty columns ####

# And change NAs to 0

# Counts

WS_invert_counts2 <-
  WS_invert_counts |> 
  select(!where(is.logical)) |> 
  mutate(across(`Unknown invertebrates`:`Worm - nematode`, 
                ~ replace_na(., 0)))


WS_zoop_counts2 <-
  WS_zoop_counts |> 
  select(!where(is.logical)) |> 
  mutate(across(`Zooplankton - superorder Cladocera`:`Zooplankton - order Cyclopoida`, 
                ~ replace_na(., 0)))

# Weights

WS_invert_weights2 <-
  WS_invert_weights |> 
  select(!where(is.logical)) |> 
  mutate(across(`Unknown`:`Worm - nematode`, 
                ~ replace_na(., 0)))


WS_zoop_weights2 <-
  WS_zoop_weights |> 
  select(!where(is.logical)) |> 
  mutate(across(`Zooplankton Bulk`:`Zooplankton - superorder Cladocera family Daphiniidae`, 
                ~ replace_na(., 0)))


## STEP TWO: Put counts and weights into long form ####

# Counts
WS_invert_counts_long <-
  WS_invert_counts2 |> 
  pivot_longer(cols = `Unknown invertebrates`:`Worm - nematode`,
               names_to = "taxon",
               values_to = "count")

WS_zoop_counts_long <- 
  WS_zoop_counts2 |> 
  pivot_longer(cols = `Zooplankton - superorder Cladocera`:`Zooplankton - order Cyclopoida`,
               names_to = "taxon",
               values_to = "count")

# Weights
WS_invert_weights_long <-
  WS_invert_weights2 |> 
  pivot_longer(cols = `Unknown`:`Worm - nematode`,
               names_to = "taxon",
               values_to = "weight")

# Just use total zooplankton weights for these

WS_zoop_weights_long <- 
  WS_zoop_weights2 |> 
  mutate(taxon = "Microcrustacea",
         weight = `Zooplankton Bulk`) |> 
  select(lake, date, species, number, sample_ID, PIT, taxon, weight)

## STEP THREE: Merge invert and zoop data ####

WS_counts_long <-
  rbind(WS_invert_counts_long,
        WS_zoop_counts_long)

WS_weights_long <-
  rbind(WS_invert_weights_long,
        WS_zoop_weights_long)

## STEP FOUR: Join in taxonomic data ####

# Load look-up table

taxon_table <- read.csv("taxon_lookup.csv")

# Make sure the right names are there and merge

# Counts

WS_counts_long$taxon %in%
  taxon_table$taxon  # good

WS_counts_long2 <-
  WS_counts_long |> 
  left_join(taxon_table,
            by = "taxon")

# Weights

WS_weights_long$taxon %in%
  taxon_table$taxon  # good

WS_weights_long2 <-
  WS_weights_long |> 
  left_join(taxon_table,
            by = "taxon")

## STEP FIVE: Trim, aggregate, and visualize data ####

### Counts ####

unique(WS_counts_long2$new_name)
unique(WS_counts_long2$class)
unique(WS_counts_long2$order)
unique(WS_counts_long2$family)

# Drop unknowns and plant material

WS_counts_long_trimmed <-
  WS_counts_long2 |> 
  filter(new_name != "Unidentified Invertebrate Parts" &
           new_name != "Nematode" &
           new_name != "Crustacean")  # other crustacean

unique(WS_counts_long_trimmed$new_name)
unique(WS_counts_long_trimmed$class)
unique(WS_counts_long_trimmed$order)
unique(WS_counts_long_trimmed$family)

# Make a summary plot by class

WS_counts_class <- 
  WS_counts_long_trimmed |> 
  group_by(lake, sample_ID, class) |> 
  summarize(count = sum(count)) |> 
  ungroup()

tiff(filename = "WS Diet - Count by Class.tiff",
     width = 18,
     height = 8,
     units = "cm",
     res = 300)

ggplot(WS_counts_class,
       aes(x = sample_ID,
           y = count,
           fill = class)) +
  geom_col(colour = "black",
           width = 0.75,
           linewidth = 0.2) +
  labs(x = "Sample",
       y = "Number of Individuals") +
  scale_fill_viridis_d(option = "turbo",
                       name = "Order") +
  scale_y_continuous(expand = c(0, 1)) +
  facet_wrap(~ lake,
             scales = "free_x") +
  theme1 +
  theme(axis.text.x = element_blank())

dev.off()

### Weights ####

unique(WS_weights_long2$new_name)
unique(WS_weights_long2$class)
unique(WS_weights_long2$order)
unique(WS_weights_long2$family)

# Drop unknowns and plant material

WS_weights_long_trimmed <-
  WS_weights_long2 |> 
  filter(new_name != "Unidentified" &
           new_name != "Unidentified Invertebrate Parts" &
           new_name != "Unidentified Invertebrate" &
           new_name != "Nematode" &
           new_name != "Crustacean")  # other crustacean

unique(WS_weights_long_trimmed$new_name)
unique(WS_weights_long_trimmed$class)
unique(WS_weights_long_trimmed$order)
unique(WS_weights_long_trimmed$family)

# Make a summary plot by name

WS_weights_name <- 
  WS_weights_long_trimmed |> 
  group_by(lake, sample_ID, new_name) |> 
  summarize(weight = sum(weight)) |> 
  ungroup()

tiff(filename = "WS Diet - Weight by Group.tiff",
     width = 18,
     height = 8,
     units = "cm",
     res = 300)

ggplot(WS_weights_name,
       aes(x = sample_ID,
           y = weight,
           fill = new_name)) +
  geom_col(colour = "black",
           width = 0.75,
           linewidth = 0.2) +
  labs(x = "Sample",
       y = "Weight (g)") +
  scale_fill_viridis_d(option = "turbo",
                       name = "Order") +
  scale_y_continuous(expand = c(0, 0.001)) +
  facet_wrap(~ lake,
             scales = "free_x") +
  theme1 +
  theme(axis.text.x = element_blank())

dev.off()
