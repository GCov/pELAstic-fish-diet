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

# Only working with zooplankton counts here

NRBD_zoop_counts <- read_csv("NRBD_diet_zoop_counts.csv")

# Data wrangling ####

## STEP ONE: Drop empty columns ####

# And change NAs to 0

NRBD_zoop_counts2 <-
  NRBD_zoop_counts |>  
  select(lake:PIT | 
           (c(`Unknown Zooplankton`:`Zooplankton - order Cyclopoida family Cyclopidae`) & 
              where(~ any(!is.na(.x) & .x != 0))))

## STEP TWO: Put counts and weights into long form ####

NRBD_zoop_counts_long <- 
  NRBD_zoop_counts2 |> 
  pivot_longer(cols = `Unknown Zooplankton`:`Zooplankton - order Cyclopoida`,
               names_to = "taxon",
               values_to = "count")

## STEP THREE: Convert NAs to 0s ####

# replace NAs with 0
NRBD_zoop_counts_long$count[is.na(NRBD_zoop_counts_long$count)] <- 0

## STEP FOUR: Join in taxonomic data ####

# Load look-up table

taxon_table <- read.csv("taxon_lookup.csv")

# Make sure the right names are there and merge


NRBD_zoop_counts_long$taxon %in%
  taxon_table$taxon  # good

NRBD_counts_long <-
  NRBD_zoop_counts_long |> 
  left_join(taxon_table,
            by = "taxon")

## STEP FIVE: Trim, aggregate, and visualize data ####

### Counts ####

unique(NRBD_counts_long$new_name)
unique(NRBD_counts_long$class)
unique(NRBD_counts_long$order)
unique(NRBD_counts_long$family)

# Make a summary plot

tiff(filename = "Northern Redbelly Dace Diet - Count by Order.tiff",
     width = 18,
     height = 20,
     units = "cm",
     res = 300)

ggplot(NRBD_counts_long, aes(x = sample_ID, y = count, fill = order)) +
  geom_col(colour = "black",
           linewidth = 0.2) +
  ggtitle(label = "L373 Northern Redbelly Dace - 2025\nCount Data") +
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
