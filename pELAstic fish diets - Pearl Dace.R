# Load libraries ####

library(tidyverse)
library(readr)

# Helper code ####

# theme for ggplot
theme1 <-
  theme_classic(base_size = 12, base_family = "serif") +
  theme(
    # Background
    plot.background = element_rect(fill = "white", colour = NA),
    panel.background = element_blank(),
    
    # Axes
    axis.line = element_line(colour = "grey30", linewidth = 0.5),
    axis.text = element_text(size = 11, colour = "grey20"),
    axis.title = element_text(size = 12, colour = "grey10"),
    axis.ticks = element_line(colour = "grey30", linewidth = 0.4),
    axis.ticks.length = unit(0.15, "cm"),
    
    # Facets
    strip.background = element_blank(),
    strip.text = element_text(size = 12, face = "bold"),
    panel.spacing = unit(1.2, "lines"),
    
    # Legend
    legend.background = element_blank(),
    legend.key = element_blank(),
    legend.text = element_text(size = 11),
    legend.title = element_text(size = 11, face = "bold"),
    legend.key.size = unit(0.45, "cm"),
    legend.spacing = unit(0.3, "cm"),
    
    # Titles
    plot.title = element_text(size = 14, face = "bold",
                              margin = margin(b = 8)),
    plot.subtitle = element_text(size = 11, colour = "grey30",
                                 margin = margin(b = 10)),
    plot.caption = element_text(size = 9, colour = "grey40"),
    
    # Margins
    plot.margin = margin(10, 12, 10, 10)
  )

# Load data ####

# Counts
PD_invert_counts <- read_csv("PD_diet_invert_counts.csv")
PD_zoop_counts <- read_csv("PD_diet_zoop_counts.csv")

# Weights
PD_invert_weights <- read_csv("PD_diet_invert_weights.csv")
PD_zoop_weights <- read_csv("PD_diet_zoop_weights.csv")

# Data wrangling ####

## STEP ONE: Drop empty columns ####

# And change NAs to 0

# Counts

PD_invert_counts2 <-
  PD_invert_counts |> 
  select(lake:PIT | 
           (c(`Unknown`:`Plant - wood`) & 
              where(~ any(!is.na(.x) & .x != 0))))


PD_zoop_counts2 <-
  PD_zoop_counts |>  
  select(lake:PIT | 
           (c(`Zooplankton - superorder Cladocera`:`Zooplankton - order Cyclopoida family Cyclopidae`) & 
              where(~ any(!is.na(.x) & .x != 0))))

# Weights

PD_invert_weights2 <-
  PD_invert_weights |>
  select(lake:PIT | 
           (c(`Unknown`:`Plant - wood`) & 
              where(~ any(!is.na(.x) & .x != 0))))


PD_zoop_weights2 <-
  PD_zoop_weights |> 
  select(lake:PIT | 
           (c(`Zooplankton - superorder Cladocera`:`Zooplankton - order Cyclopoida family Cyclopidae`) & 
              where(~ any(!is.na(.x) & .x != 0))))


## STEP TWO: Put counts and weights into long form ####

# Counts
PD_invert_counts_long <-
  PD_invert_counts2 |> 
  pivot_longer(cols = `Unknown invertebrates`:`Plant - wood`,
               names_to = "taxon",
               values_to = "count")

PD_zoop_counts_long <- 
  PD_zoop_counts2 |> 
  pivot_longer(cols = `Zooplankton - superorder Cladocera`:`Zooplankton - order Cyclopoida`,
               names_to = "taxon",
               values_to = "count")

# Weights
PD_invert_weights_long <-
  PD_invert_weights2 |> 
  pivot_longer(cols = `Unknown invertebrates`:`Plant - wood`,
               names_to = "taxon",
               values_to = "weight")

# Just use total zooplankton weights for these

PD_zoop_weights_long <- 
  PD_zoop_weights2 |> 
  pivot_longer(cols = `Zooplankton - superorder Cladocera`:`Zooplankton - superorder Cladocera family Sididae`,
               names_to = "taxon",
               values_to = "weight")

## STEP THREE: Merge invert and zoop data ####

PD_counts_long <-
  rbind(PD_invert_counts_long,
        PD_zoop_counts_long)

# replace NAs with 0
PD_counts_long$count[is.na(PD_counts_long$count)] <- 0


PD_weights_long <-
  rbind(PD_invert_weights_long,
        PD_zoop_weights_long)

PD_weights_long$weight[is.na(PD_weights_long$weight)] <- 0

## STEP FOUR: Join in taxonomic data ####

# Load look-up table

taxon_table <- read.csv("taxon_lookup.csv")

# Make sure the right names are there and merge

# Counts

PD_counts_long$taxon %in%
  taxon_table$taxon  # good

PD_counts_long2 <-
  PD_counts_long |> 
  left_join(taxon_table,
            by = "taxon")

# Weights

PD_weights_long$taxon %in%
  taxon_table$taxon  # good

PD_weights_long2 <-
  PD_weights_long |> 
  left_join(taxon_table,
            by = "taxon")

## STEP FIVE: Trim, aggregate, and visualize data ####

### Counts ####

unique(PD_counts_long2$new_name)
unique(PD_counts_long2$class)
unique(PD_counts_long2$order)
unique(PD_counts_long2$family)

# Drop unknowns and plant material

PD_counts_long_trimmed <-
  PD_counts_long2 |> 
  filter(new_name != "Unidentified Invertebrate Parts" &
           new_name != "Other Plant" &
           new_name != "Wood")  # other crustacean

unique(PD_counts_long_trimmed$new_name)
unique(PD_counts_long_trimmed$class)
unique(PD_counts_long_trimmed$order)
unique(PD_counts_long_trimmed$family)

# Make a summary plot

tiff(filename = "Pearl Dace Diet - Count by Order.tiff",
     width = 18,
     height = 20,
     units = "cm",
     res = 300)

ggplot(PD_counts_long_trimmed, aes(x = sample_ID, y = count, fill = order)) +
  geom_col(colour = "black",
           linewidth = 0.2) +
  ggtitle(label = "Pearl Dace - 2025\nCount Data") +
  facet_grid(new_name ~ lake, scales = "free") +
  scale_fill_viridis_d(option = "turbo",
                       name = "Order") +
  labs(x = "Sample",
       y = "Number of individuals") +
  theme1 +
  theme(legend.position = "bottom",
        axis.text.x = element_blank(),
        strip.text.y = element_text(angle = 0))

dev.off()

# Not running weights, since they were all tiny and at the limits of the analytical balance
