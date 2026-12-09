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
  select(!where(is.logical)) |> 
  mutate(across(`Unknown invertebrates`:`Plant - wood`, 
                ~ replace_na(., 0)))


PD_zoop_counts2 <-
  PD_zoop_counts |> 
  select(!where(is.logical)) |> 
  mutate(across(`Zooplankton - superorder Cladocera`:`Zooplankton - order Cyclopoida`, 
                ~ replace_na(., 0)))

# Weights

PD_invert_weights2 <-
  PD_invert_weights |> 
  select(!where(is.logical)) |> 
  mutate(across(`Unknown invertebrates`:`Plant - wood`, 
                ~ replace_na(., 0)))


PD_zoop_weights2 <-
  PD_zoop_weights |> 
  select(!where(is.logical)) |> 
  mutate(across(`Zooplankton - superorder Cladocera`:`Zooplankton - superorder Cladocera family Sididae`, 
                ~ replace_na(., 0)))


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

PD_zoop_weights_long <- 
  PD_zoop_weights2 |> 
  pivot_longer(cols = `Zooplankton - superorder Cladocera`:`Zooplankton - superorder Cladocera family Sididae`,
               names_to = "taxon",
               values_to = "weight")

## STEP THREE: Merge invert and zoop data ####

PD_counts_long <-
  rbind(PD_invert_counts_long,
        PD_zoop_counts_long)

PD_weights_long <-
  rbind(PD_invert_weights_long,
        PD_zoop_weights_long)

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

## STEP FIVE: Trim, aggregate, and visualize count data ####

### Counts ####

unique(PD_counts_long2$taxon)
unique(PD_counts_long2$class)
unique(PD_counts_long2$order)
unique(PD_counts_long2$family)

# Drop unknowns and plant material

PD_counts_long_trimmed <-
  PD_counts_long2 |> 
  filter(taxon != "Unknown invertebrates" &
           taxon != "Other plant" &
           taxon != "Plant - wood")

unique(PD_counts_long_trimmed$taxon)
unique(PD_counts_long_trimmed$class)
unique(PD_counts_long_trimmed$order)
unique(PD_counts_long_trimmed$family)

# Make a summary plot by order

PD_counts_order <- 
  PD_counts_long2 |> 
  group_by(lake, sample_ID, new_name) |> 
  summarize(count = sum(count)) |> 
  ungroup()

tiff(filename = "PD Diet - Count by Group.tiff",
     width = 18,
     height = 8,
     units = "cm",
     res = 300)

ggplot(PD_counts_order,
       aes(x = sample_ID,
           y = count,
           fill = new_name)) +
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
