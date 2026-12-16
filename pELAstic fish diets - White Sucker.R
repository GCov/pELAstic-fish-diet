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
  select(lake:PIT | 
           (c(`Unknown`:`Plant - wood`) & 
              where(~ any(!is.na(.x) & .x != 0))))


WS_zoop_counts2 <-
  WS_zoop_counts |>  
  select(lake:PIT | 
           (c(`Zooplankton - superorder Cladocera`:`Zooplankton - order Cyclopoida family Cyclopidae`) & 
              where(~ any(!is.na(.x) & .x != 0))))

# Weights

WS_invert_weights2 <-
  WS_invert_weights |>
  select(lake:PIT | 
           (c(`Unknown`:`Plant - wood`) & 
              where(~ any(!is.na(.x) & .x != 0))))


WS_zoop_weights2 <-
  WS_zoop_weights |> 
  select(lake:PIT | 
           (c(`Zooplankton Bulk`:`Zooplankton - order Cyclopoida family Cyclopidae`) & 
              where(~ any(!is.na(.x) & .x != 0))))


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

# replace NAs with 0
WS_counts_long$count[is.na(WS_counts_long$count)] <- 0


WS_weights_long <-
  rbind(WS_invert_weights_long,
        WS_zoop_weights_long)

WS_weights_long$weight[is.na(WS_weights_long$weight)] <- 0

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
  group_by(lake, sample_ID, class, order, new_name) |> 
  summarize(count = sum(count)) |> 
  ungroup()

tiff(filename = "WS Diet - Count by Order.tiff",
     width = 18,
     height = 20,
     units = "cm",
     res = 300)

ggplot(WS_counts_class, aes(x = sample_ID, y = count, fill = order)) +
  geom_col(colour = "black",
           linewidth = 0.2) +
  ggtitle(label = "L378 White Sucker - 2025\nCount Data") +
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

unique(WS_weights_long2$new_name)
unique(WS_weights_long2$class)
unique(WS_weights_long2$order)
unique(WS_weights_long2$family)

# Drop unknowns and plant material

WS_weights_long_trimmed <-
  WS_weights_long2 |> 
  filter(new_name != "Unidentified" &
           new_name != "Nematode" &
           new_name != "Crustacean")  # other crustacean

unique(WS_weights_long_trimmed$new_name)
unique(WS_weights_long_trimmed$class)
unique(WS_weights_long_trimmed$order)
unique(WS_weights_long_trimmed$family)

# Make a summary plot by name

tiff(filename = "WS Diet - Weight by Group.tiff",
     width = 18,
     height = 10,
     units = "cm",
     res = 300)

ggplot(WS_weights_long_trimmed,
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

tiff(filename = "WS Diet - Weight Heatmap.tiff",
     width = 18,
     height = 12,
     units = "cm",
     res = 300)

ggplot(WS_weights_long_trimmed, 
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

