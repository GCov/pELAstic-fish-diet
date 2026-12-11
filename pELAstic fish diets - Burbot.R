# Load libraries ####

library(tidyverse)
library(readr)

# Helper code ####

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
  select(lake:PIT | 
           (c(`Unknown`:`Plant - wood`) & 
              where(~ any(!is.na(.x) & .x != 0))))


burbot_zoop_counts2 <-
  burbot_zoop_counts |> 
  select(lake:PIT | 
           (c(`Unknown Zooplankton`:`Zooplankton - order Cyclopoida family Cyclopidae`) & 
              where(~ any(!is.na(.x) & .x != 0))))

# Weights

burbot_invert_weights2 <-
  burbot_invert_weights |> 
  select(lake:PIT | 
           (c(`Unknown`:`Plant - wood`) & 
              where(~ any(!is.na(.x) & .x != 0))))


burbot_zoop_weights2 <-
  burbot_zoop_weights |> 
  select(lake:PIT | 
           (c(`Unknown Zooplankton`:`Zooplankton - order Cyclopoida family Cyclopidae`) & 
              where(~ any(!is.na(.x) & .x != 0))))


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

burbot_counts_long$count[is.na(burbot_counts_long$count)] <- 0

burbot_weights_long <-
  rbind(burbot_invert_weights_long,
        burbot_zoop_weights_long)

burbot_weights_long$weight[is.na(burbot_weights_long$weight)] <- 0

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

unique(burbot_counts_long2$new_name)
unique(burbot_counts_long2$class)
unique(burbot_counts_long2$order)
unique(burbot_counts_long2$family)

# Drop unknowns and parasites material

burbot_counts_long_trimmed <-
  burbot_counts_long2 |> 
  filter(new_name != "Unidentified Fish Parts" &
           new_name != "Other Worm" &
           new_name != "Tapeworm" &
           new_name != "Nematode" &
           new_name != "Unidentified Zooplankton")

unique(burbot_counts_long_trimmed$new_name)
unique(burbot_counts_long_trimmed$class)
unique(burbot_counts_long_trimmed$order)
unique(burbot_counts_long_trimmed$family)

# Make a summary plot

tiff(filename = "Burbot Diet - Counts.tiff",
     width = 18,
     height = 17,
     units = "cm",
     res = 300)

ggplot(burbot_counts_long_trimmed, 
       aes(x = sample_ID, 
           y = count, 
           fill = order)) +
  geom_col(colour = "black",
           linewidth = 0.2) +
  ggtitle(label = "L378 Burbot - 2025\nCount Data") +
  facet_wrap(~ new_name, scales = "free_y", ncol = 3) +
  scale_fill_viridis_d(option = "turbo",
                       name = "Order") +
  labs(x = "Sample",
       y = "Number of individuals") +
  theme1 +
  theme(legend.position = "bottom",
        axis.text.x = element_blank())

dev.off()

### Weights ####

unique(burbot_weights_long2$new_name)
unique(burbot_weights_long2$class)
unique(burbot_weights_long2$order)
unique(burbot_weights_long2$family)

# Drop unknowns and plant material

burbot_weights_long_trimmed <-
  burbot_weights_long2 |> 
  filter(new_name != "Unidentified" &
           new_name != "Other Worm" &
           new_name != "Tapeworm" &
           new_name != "Nematode")

unique(burbot_weights_long_trimmed$new_name)
unique(burbot_weights_long_trimmed$class)
unique(burbot_weights_long_trimmed$order)
unique(burbot_weights_long_trimmed$family)

# Make a summary plot

tiff(filename = "Burbot Diet - Weight by Group.tiff",
     width = 18,
     height = 15,
     units = "cm",
     res = 300)

ggplot(burbot_weights_long_trimmed,
       aes(x = sample_ID,
           y = weight,
           fill = new_name)) +
  ggtitle(label = "L378 White Sucker - 2025\nMass Data") +
  geom_col(colour = "black",
           width = 0.75,
           linewidth = 0.2) +
  labs(x = "Sample",
       y = "Weight (g)") +
  scale_fill_viridis_d(option = "turbo",
                       name = "Group") +
  scale_y_continuous(expand = c(0, 0.001)) +
  facet_wrap(~ lake,
             scales = "free_x") +
  theme1 +
  theme(axis.text.x = element_blank())

dev.off()

# Now, turn the weights data into a heat map

tiff(filename = "Burbot Diet - Weight Heatmap.tiff",
     width = 18,
     height = 15,
     units = "cm",
     res = 300)

ggplot(burbot_weights_long_trimmed, 
       aes(x = sample_ID, 
           y = new_name, 
           fill = weight)) +
  geom_tile() +
  ggtitle(label = "L378 White Sucker - 2025\nMass Data") +
  facet_grid(order ~ ., 
             scales = "free_y",
             space = "free_y") +
  scale_fill_viridis_c(trans = "sqrt",
                       name = "Weight (g)\nSquare root scale") +
  labs(x = "Sample",
       y = "") +
  theme1 +
  theme(axis.text.x = element_blank(),
        strip.text.y = element_text(angle = 0))

dev.off()
