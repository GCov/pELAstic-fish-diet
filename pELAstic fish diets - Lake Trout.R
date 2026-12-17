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
LT_invert_counts <- read_csv("LT_diet_invert_counts.csv")
LT_zoop_counts <- read_csv("LT_diet_zoop_counts.csv")

# Weights
LT_invert_weights <- read_csv("LT_diet_invert_weights.csv")
LT_zoop_weights <- read_csv("LT_diet_zoop_weights.csv")

# Data wrangling ####

## STEP ONE: Drop empty columns ####

# And change NAs to 0

# Counts

LT_invert_counts2 <-
  LT_invert_counts |> 
  select(lake:PIT | 
           (c(`Unknown`:`Culicidae (Mosquitoes)`) & 
              where(~ any(!is.na(.x) & .x != 0))))


LT_zoop_counts2 <-
  LT_zoop_counts |>  
  select(lake:PIT | 
           (c(`Zooplankton - superorder Cladocera`:`Zooplankton - order Cyclopoida family Cyclopidae`) & 
              where(~ any(!is.na(.x) & .x != 0))))

# Weights

LT_invert_weights2 <-
  LT_invert_weights |>
  select(lake:PIT | 
           (c(`Unknown`:`Plant - wood`) & 
              where(~ any(!is.na(.x) & .x != 0))))


LT_zoop_weights2 <-
  LT_zoop_weights |> 
  select(lake:PIT | 
           (c(`Zooplankton - superorder Cladocera`:`Zooplankton Bulk`) & 
              where(~ any(!is.na(.x) & .x != 0))))


## STEP TWO: Put counts and weights into long form ####

# Counts
LT_invert_counts_long <-
  LT_invert_counts2 |> 
  pivot_longer(cols = `Unknown`:`Culicidae (Mosquitoes)`,
               names_to = "taxon",
               values_to = "count")

LT_zoop_counts_long <- 
  LT_zoop_counts2 |> 
  pivot_longer(cols = `Zooplankton - superorder Cladocera`:`Zooplankton - order Cyclopoida`,
               names_to = "taxon",
               values_to = "count")

# Weights
LT_invert_weights_long <-
  LT_invert_weights2 |> 
  pivot_longer(cols = `Unknown`:`Worm - nematode`,
               names_to = "taxon",
               values_to = "weight")

# Just use total zooplankton weights for these

LT_zoop_weights_long <- 
  LT_zoop_weights2 |> 
  mutate(taxon = "Microcrustacea",
         weight = `Zooplankton Bulk`) |> 
  select(lake, date, species, number, sample_ID, PIT, taxon, weight)

## STEP THREE: Merge invert and zoop data ####

LT_counts_long <-
  rbind(LT_invert_counts_long,
        LT_zoop_counts_long)

# replace NAs with 0
LT_counts_long$count[is.na(LT_counts_long$count)] <- 0


LT_weights_long <-
  rbind(LT_invert_weights_long,
        LT_zoop_weights_long)

LT_weights_long$weight[is.na(LT_weights_long$weight)] <- 0

## STEP FOUR: Join in taxonomic data ####

# Load look-up table

taxon_table <- read.csv("taxon_lookup.csv")

# Make sure the right names are there and merge

# Counts

LT_counts_long$taxon %in%
  taxon_table$taxon  # good

LT_counts_long2 <-
  LT_counts_long |> 
  left_join(taxon_table,
            by = "taxon")

# Weights

LT_weights_long$taxon %in%
  taxon_table$taxon  # good

LT_weights_long2 <-
  LT_weights_long |> 
  left_join(taxon_table,
            by = "taxon")

## STEP FIVE: Trim, aggregate, and visualize data ####

### Counts ####

# First extract years and sampling months from the data

LT_counts_long2 <-
  LT_counts_long2 |> 
  mutate(sampling_date = as.Date(date,
                                 format = "%m/%d/%Y"),
         year = as.numeric(format(sampling_date, "%Y")),
         month = as.numeric(format(sampling_date, "%m")),
         lake = as.factor(lake))

unique(LT_counts_long2$new_name)
unique(LT_counts_long2$class)
unique(LT_counts_long2$order)
unique(LT_counts_long2$family)

# Drop unknowns and parasites

LT_counts_long_trimmed <-
  LT_counts_long2 |> 
  filter(new_name != "Unidentified" &
           new_name != "Unidentified Invertebrate Parts" &
           new_name != "Unidentified Fish Parts" &
           new_name != "Nematode")  # other crustacean

unique(LT_counts_long_trimmed$new_name)
unique(LT_counts_long_trimmed$class)
unique(LT_counts_long_trimmed$order)
unique(LT_counts_long_trimmed$family)

# Make a summary plot

LT_counts_class <- 
  LT_counts_long_trimmed |> 
  group_by(lake, sampling_date, year, month, sample_ID, class, order, new_name) |> 
  summarize(count = sum(count)) |> 
  ungroup()

tiff(filename = "LT Diet - Count by Order.tiff",
     width = 18,
     height = 22,
     units = "cm",
     res = 300)

ggplot(LT_counts_class, aes(x = sampling_date, y = new_name, fill = order,
                            size = count)) +
  geom_vline(aes(xintercept = as.Date("2023-06-07")),
             linetype = "dashed",
             linewidth = 0.2) +
  geom_point(colour = "black",
             shape = 21) +
  ggtitle(label = "Lake Trout\nCount Data") +
  facet_wrap(. ~ lake, scales = "free_y",
             ncol = 1) +
  scale_fill_viridis_d(option = "turbo",
                       name = "Order") +
  scale_size_continuous(name = "Count \n(square root \ntransform)",
                        transform = "sqrt") +
  labs(x = "Sampling date",
       y = "") +
  theme1

dev.off()

### Weights ####

# Extract years and months

LT_weights_long2 <-
  LT_weights_long2 |> 
  mutate(sampling_date = as.Date(date,
                                 format = "%m/%d/%Y"),
         year = as.numeric(format(sampling_date, "%Y")),
         month = as.numeric(format(sampling_date, "%m")),
         period = ifelse(sampling_date >= "2023-06-07",
                         "After",
                         "Before"))

LT_weights_long2$period <- factor(LT_weights_long2$period,
                                  levels = c("Before",
                                             "After"))

unique(LT_weights_long2$new_name)
unique(LT_weights_long2$class)
unique(LT_weights_long2$order)
unique(LT_weights_long2$family)

# Combine 'Unknown fish' and 'Other Fish'

LT_weights_long3 <-
  LT_weights_long2 |> 
  mutate(new_name = new_name |> 
           replace_values("Other Fish" ~ "Unknown fish")) |> 
  group_by(lake, sampling_date, year, month, period, species.x, sample_ID, 
           PIT, new_name, class, order, family) |> 
  summarize(weight = sum(weight)) |> 
  ungroup()

# Drop unknowns and plant material

LT_weights_long_trimmed <-
  LT_weights_long3 |> 
  filter(new_name != "Unidentified" &
           new_name != "Unidentified Invertebrate Parts" &
           new_name != "Nematode")

unique(LT_weights_long_trimmed$new_name)
unique(LT_weights_long_trimmed$class)
unique(LT_weights_long_trimmed$order)
unique(LT_weights_long_trimmed$family)

# Make a summary plot by name

tiff(filename = "LT Diet - Weight by Group.tiff",
     width = 18,
     height = 18,
     units = "cm",
     res = 300)

ggplot(LT_weights_long_trimmed,
       aes(x = sample_ID,
           y = weight,
           fill = new_name)) +
  ggtitle(label = "Lake Trout\nMass Data") +
  geom_col(colour = "black",
           width = 0.75,
           linewidth = 0.2) +
  labs(x = "Sample",
       y = "Weight (g)") +
  scale_fill_viridis_d(option = "turbo",
                       name = "Group") +
  scale_y_continuous(expand = c(0, 0.001)) +
  facet_wrap(~ year + lake,
             scale = "free_x",
             ncol = 3) +
  theme1 +
  theme(axis.text.x = element_blank())

dev.off()

# Now, turn the weights data into a heat map

tiff(filename = "LT Diet - Weight Heatmap.tiff",
     width = 18,
     height = 20,
     units = "cm",
     res = 300)

ggplot(LT_weights_long_trimmed, 
       aes(x = sample_ID, 
           y = new_name, 
           fill = weight)) +
  geom_tile() +
  ggtitle(label = "Lake Trout\nMass Data") +
  facet_grid(order + lake ~ year, 
             scales = "free",
             space = "free_y") +
  scale_fill_viridis_c(trans = "sqrt",
                       name = "Weight (g)\nSquare root scale") +
  labs(x = "Sample",
       y = "") +
  theme1 +
  theme(strip.text.y = element_text(angle = 0),
        axis.text.x = element_blank(),
        axis.ticks.x = element_blank(),
        panel.spacing = unit(0.3, "lines"),
        legend.position = "bottom")

dev.off()