# DATA EXPLORATION
# 
# LIBRARIES
# 

library(packcircles)
library(ggplot2)
library(dplyr)
library(tidyr)
library(ggraph)
library(tidygraph)
library(treemapify)

# TRAIT COVERAGE ANALYSIS
# 
trait_freq <- measurement %>%
  count(trait, name = "n_measurements") %>%
  left_join(
    traits %>%
      select(trait, traitCategory),
    by = "trait"
  ) %>%
  mutate(
    percMeasurement = 
      100 * n_measurements / sum(n_measurements),
    label = paste0(round(percMeasurement, 1), "%")
  )

trait_cat_freq <- trait_freq %>%
  filter(traitCategory != "Other") %>%
  group_by(traitCategory) %>%
  summarise(
    n_measurements = sum(n_measurements),
    .groups = "drop"
  ) %>%
  mutate(
    percMeasurement = 100 * n_measurements / sum(n_measurements)
  ) %>%
  arrange(desc(n_measurements))


trait_freq_simplified <- trait_freq %>%
  filter(traitCategory != "Other") %>%
  mutate(
    trait = if_else(
      percMeasurement < 2,
      paste("Other", traitCategory, "traits"),
      trait
    )
  ) %>%
  group_by(traitCategory, trait) %>%
  summarise(
    n_measurements = sum(n_measurements),
    .groups = "drop"
  ) %>%
  mutate(
    percMeasurement = round(
      100 * n_measurements / sum(trait_freq_simplified <- trait_freq %>%
  filter(traitCategory != "Other") %>%
  mutate(
    trait = if_else(
      percMeasurement < 2,
      paste("Other", traitCategory, "traits"),
      trait
    )
  ) %>%
  group_by(traitCategory, trait) %>%
  summarise(
    n_measurements = sum(n_measurements),
    .groups = "drop"
  ) %>%
  mutate(
    percMeasurement = round(
      100 * n_measurements / sum(trait_freq_simplified <- trait_freq %>%
  filter(traitCategory != "Other") %>%
  mutate(
    trait = if_else(
      percMeasurement < 2,
      paste("Other", traitCategory, "traits"),
      trait
    )
  ) %>%
  group_by(traitCategory, trait) %>%
  summarise(
    n_measurements = sum(n_measurements),
    .groups = "drop"
  ) %>%
  mutate(
    percMeasurement = round(
      100 * n_measurements / sum(n_measurements),
      1
    ),
    label = paste0(percMeasurement, "%")
  ) %>%
  arrange(desc(n_measurements))),
      1
    ),
    label = paste0(percMeasurement, "%")
  ) %>%
  arrange(desc(n_measurements))),
      1
    ),
    label = paste0(percMeasurement, "%")
  ) %>%
  arrange(desc(n_measurements))

trait_freq_simplified <- trait_freq %>%
  filter(traitCategory != "Other") %>%
  mutate(
    trait = case_when(
      trait %in% c(
        "Body shape taxon-specific (categorical restricted)",
        "Body shape verbatim (categorical unrestricted)"
      ) ~ "Body shape",
      TRUE ~ trait
    )
  ) %>%
  group_by(traitCategory, trait) %>%
  summarise(
    n_measurements = sum(n_measurements),
    .groups = "drop"
  ) %>%
  mutate(
    percMeasurement = 100 * n_measurements / sum(n_measurements)
  ) %>%
  mutate(
    trait = if_else(
      percMeasurement < 2,
      paste("Other", traitCategory, "traits"),
      trait
    )
  ) %>%
  group_by(traitCategory, trait) %>%
  summarise(
    n_measurements = sum(n_measurements),
    .groups = "drop"
  ) %>%
  mutate(
    percMeasurement = 100 * n_measurements / sum(n_measurements),,
    label = paste0(round(percMeasurement, 1), "%")
  ) %>%
  arrange(desc(n_measurements))

sum(trait_freq_simplified$percMeasurement)

trait_cat_cols <- c(
  "Behavioral"    = "#A2CEAAFF",
  "Life-history"    = "#F47942FF",
  "Morphological"  = "#638B66FF",
  "Phenological"  = "#B66353FF",
  "Physiological"      = "#4F6980FF"
) 
# selected from ggthemes - Miller_Stone
#c("#4F6980FF", "#849DB1FF", "#A2CEAAFF", "#638B66FF", 
# "#BFBB60FF", "#F47942FF", "#FBB04EFF", "#B66353FF", 
#  "#D7CE9FFF", "#B9AA97FF", "#7E756DFF")

ggplot(trait_freq_simplified, 
       aes(y= reorder(trait, n_measurements), 
                       x = n_measurements, 
                       fill = traitCategory))+
  geom_bar(stat = "identity")+
  theme_minimal()+
  theme(legend.position = "none",
        axis.text = element_text(size = 12),
        axis.title = element_text(size = 14))+
  paletteer:: scale_fill_paletteer_d("ggthemes::Miller_Stone")+
  labs(x = "Number of trait measurements", y= "Trait")+
  geom_text(
    aes(label = paste0(round(percMeasurement, 0), "%")),
    position = position_stack(vjust = 0.5),
    color = "white",
    size = 3.5, fontface = "bold"
  ) +
  theme(
    legend.position = "bottom"
  )+
  guides(fill = guide_legend(title = "Phylum"))

ggplot(trait_freq_simplified, 
       aes(y= reorder(trait, n_measurements), 
           x = n_measurements, 
           fill = traitCategory))+
  geom_bar(stat = "identity")+
  theme_minimal()+
  theme(legend.position = "none",
        axis.text = element_text(size = 12),
        axis.title = element_text(size = 14))+
  scale_fill_manual(values = trait_cat_cols )+
  labs(x = "Number of trait measurements", y= "Trait")+
  geom_text(
    aes(label = paste0(round(percMeasurement, 0), "%")),
    position = position_stack(vjust = 0.5),
    color = "white",
    size = 3.5, fontface = "bold"
  ) +
  theme(
    legend.position = "bottom"
  )

ggplot(
  trait_freq_simplified,
  aes(
    x = reorder(trait, n_measurements),
    y = n_measurements,
    fill = traitCategory
  )
) +
  geom_col() +
  coord_flip() +
  labs(
    x = NULL,
    y = "Number of measurements",
    fill = "Trait category"
  ) +
  theme_bw() +
  theme(
    legend.position = "bottom"
  )

ggplot(
  trait_freq_simplified,
  aes(
    x = reorder(trait, percMeasurement),
    y = percMeasurement,
    fill = traitCategory
  )
) +
  geom_col() +
  geom_text(
    aes(label = label),
    hjust = -0.1,
    size = 3
  ) +
  coord_flip() +
  labs(
    x = NULL,
    y = "% of all measurements",
    fill = "Trait category"
  ) +
  theme_bw()

trait_freq_simplified_tree <- trait_freq_simplified %>%
  group_by(traitCategory) %>%
  mutate(
    trait = case_when(
      n() == 1 ~ traitCategory,
      n() > 1 & grepl("^Other .* traits$", trait) ~ "Other",
      TRUE ~ trait
    )
  ) %>%
  ungroup()

trait_freq_simplified_tree <- trait_freq_simplified_tree %>%
  arrange(desc(percMeasurement)) 

category_order <- trait_freq_simplified_tree %>%
  group_by(traitCategory) %>%
  summarise(
    totalPerc = sum(percMeasurement),
    .groups = "drop"
  ) %>%
  arrange(desc(totalPerc)) %>%
  pull(traitCategory)

trait_freq_simplified_tree <- trait_freq_simplified_tree %>%
  mutate(
    traitCategory = factor(
      traitCategory,
      levels = category_order
    )
  )


category_trait_treemap <- ggplot(
  trait_freq_simplified_tree,
  aes(
    area = n_measurements,
    fill = traitCategory,
    subgroup = traitCategory,
    label = paste0(trait, "\n", label)
  )
) +
  geom_treemap(color = "white", size = 2) +
  geom_treemap_subgroup_border(
    colour = "black",
    linewidth = 2
  ) +
  geom_treemap_text(
    place = "centre",
    grow = TRUE,
    reflow = TRUE,
    colour = "white"
  ) +
  theme_minimal()+
  scale_fill_manual(values = trait_cat_cols) + 
  guides(fill = guide_legend(title = "Trait category",
                             position = "bottom"))


category_trait_treemap <- ggplot(
  trait_freq_simplified_tree,
  aes(
    area = n_measurements,
    fill = traitCategory,
    subgroup = traitCategory,
    label = paste0(trait, "\n", label)
  )
) +
  geom_treemap(color = "white", size = 2) +
  geom_treemap_subgroup_border(
    colour = "black",
    linewidth = 2
  ) +
  geom_treemap_text(
    place = "centre",
    grow = TRUE,
    reflow = TRUE,
    colour = "white"
  ) +
  theme_minimal()+
  paletteer:: scale_fill_paletteer_d("ggthemes::Miller_Stone")+
  guides(fill = guide_legend(title = "Trait category",
                             position = "bottom"))


category_trait_treemap

ggsave(category_trait_treemap,
       filename = "category_trait_treemap.png",
       path = here("Output"),
       dpi = 300, width = 12.5, height = 7)

## ALTERNATIVE VIZ
## 
library(ggrepel)
library(packcircles)
library(ggforce) # for geom_circle

packing <- circleProgressiveLayout(
  trait_freq_simplified_tree$n_measurements,
  sizetype = "area"
)

plot_data <- cbind(
  trait_freq_simplified_tree,
  packing
)

ggplot(plot_data) +
  geom_circle(
    aes(
      x0 = x,
      y0 = y,
      r = radius,
      fill = traitCategory
    ),
    colour = "white"
  ) +
  geom_text(
    aes(
      x = x,
      y = y,
      label = ifelse(
        percMeasurement >= 2,
        paste0(trait, "\n", round(percMeasurement,1), "%"),
        ""
      )
    )
  ) +
  scale_fill_manual(values = trait_cat_cols)+
  coord_equal() +
  theme_void()

#### Separate packing by category then a posteriori clustering

circles <- trait_freq_simplified_tree %>%
  group_by(traitCategory) %>%
  group_modify(~{
    
    packing <- circleProgressiveLayout(
      .x$n_measurements,
      sizetype = "area"
    )
    
    cbind(.x, packing)
    
  }) %>%
  ungroup()

cluster_sizes <- circles %>%
  group_by(traitCategory) %>%
  summarise(
    cluster_radius = max(sqrt(x^2 + y^2) + radius),
    .groups = "drop"
  )

gap <- 1

cluster_sizes <- cluster_sizes %>%
  mutate(
    offset = cumsum(
      lag(
        2 * cluster_radius + gap,
        default = 0
      )
    )
  )

circles <- circles %>%
  left_join(
    cluster_sizes,
    by = "traitCategory"
  ) %>%
  mutate(
    x = x + offset
  )

ggplot(circles) +
  geom_circle(
    aes(
      x0 = x,
      y0 = y,
      r = radius,
      fill = traitCategory
    ),
    colour = "white"
  ) +
  geom_text(
    aes(
      x = x,
      y = y,
      label = ifelse(
        percMeasurement >= 2,
        paste0(
          trait,
          "\n",
          round(percMeasurement,1),
          "%"
        ),
        ""
      )
    ),
    size = 3
  ) +
  scale_fill_manual(values = trait_cat_cols) +
  coord_equal() +
  theme_void()

# another try
# 


# Pack circles within each category
circles <- trait_freq_simplified_tree %>%
  group_by(traitCategory) %>%
  group_modify(~{
    
    packing <- circleProgressiveLayout(
      .x$n_measurements,
      sizetype = "area"
    )
    
    cbind(.x, packing)
    
  }) %>%
  ungroup()

# Define category centres
category_centres <- data.frame(
  traitCategory = levels(trait_freq_simplified_tree$traitCategory),
  angle = c(90, 18, -54, -126, -198) * pi / 180
) %>%
  mutate(
    cx = 15 * cos(angle),
    cy = 15 * sin(angle)
  )

# Move each cluster to its centre
circles <- circles %>%
  left_join(
    category_centres,
    by = "traitCategory"
  ) %>%
  mutate(
    x = x + cx,
    y = y + cy
  )


ggplot(circles) +
  geom_circle(
    aes(
      x0 = x,
      y0 = y,
      r = radius,
      fill = traitCategory
    ),
    colour = "white",
    linewidth = 0.4
  ) +
  geom_text(
    aes(
      x = x,
      y = y,
      label = ifelse(
        percMeasurement >= 2,
        paste0(
          trait,
          "\n",
          round(percMeasurement,1),
          "%"
        ),
        ""
      )
    ),
    size = 3.5
  ) +
  scale_fill_manual(values = trait_cat_cols) +
  coord_equal() +
  theme_void()


### CLUSTER-LEVEL CIRCLE PACKING
### Treat each category as a "super bubble":
category_freq <- trait_freq_simplified_tree %>%
  group_by(traitCategory) %>%
  summarise(
    n_measurements = sum(n_measurements),
    .groups = "drop"
  )

### Pack these category circles:
category_layout <- circleProgressiveLayout(
  category_freq$n_measurements,
  sizetype = "area"
)

category_centres <- cbind(
  category_freq,
  category_layout
)

category_centres <- category_centres %>%
  mutate(
    x = case_when(
      traitCategory == "Phenological" ~ x - 3,
      TRUE ~ x
    ),
    y = case_when(
      traitCategory == "Phenological" ~ y + 2,
      TRUE ~ y
    )
  )

circles <- trait_freq_simplified_tree %>%
  group_by(traitCategory) %>%
  group_modify(~{
    
    packing <- circleProgressiveLayout(
      .x$n_measurements,
      sizetype = "area"
    )
    
    cbind(.x, packing)
    
  }) %>%
  ungroup()

circles <- circles %>%
  left_join(
    category_centres %>%
      select(
        traitCategory,
        cx = x,
        cy = y
      ),
    by = "traitCategory"
  ) %>%
  mutate(
    x = x + cx,
    y = y + cy
  )



ggplot() +

  
  # Trait circles
  geom_circle(
    data = circles,
    aes(
      x0 = x,
      y0 = y,
      r = radius,
      fill = traitCategory
    ),
    colour = "white",
    linewidth = 0.4,
    alpha = 0.9
  ) +
  
  # Trait labels
  geom_text(
    data = circles,
    aes(
      x = x,
      y = y,
      label = ifelse(
        percMeasurement >= 2,
        paste0(
          trait,
          "\n",
          round(percMeasurement, 1),
          "%"
        ),
        ""
      )
    ),
    size = 3.5,
    lineheight = 0.9
  ) +
  
  geom_text_repel(
    data = category_centres,
    aes(
      x = x,
      y = y,
      label = traitCategory
    ),
    fontface = "bold",
    size = 5,
    segment.color = NA,
    box.padding = 1,
    force = 5
  )+
  
  scale_fill_manual(values = trait_cat_cols) +

  
  theme_void() +
  
  theme(
    legend.position = "none"
  ) +
  
  labs(
    title = "Trait representation in CTD measurements",
    subtitle = "Bubble area proportional to the number of measurements"
  )

circles %<>%
  mutate(trait_label_bubble = 
           case_when(
             trait == "Individual growth rate" ~ 
               paste0("Growth", "\n","rate"),
             trait == "Sexual reproduction" ~ 
               paste0("Sexual", "\n","reproduction"),
             trait == "Environmental position" ~ 
               paste0("Environmental", "\n","position"),
             trait == "Dispersal stage" ~ 
               paste0("Dispersal", "\n","stage"),
             trait == "Vertical occupancy" ~ 
               paste0("Vertical", "\n","occupancy"),
             trait == "Bioerosion guild" ~ 
               paste0("Bioerosion", "\n","guild"),
             trait == "Physiological" ~ "",
             TRUE ~ trait
           )
  )

trait_cat_cols2 <- c(
  "Behavioral"    = "#4F6980FF",
  "Life-history"    = "#F47942FF",
  "Morphological"  = "#638B66FF",
  "Phenological"  = "#FBB04EFF",
  "Physiological"      = "#B66353FF"
) 
# selected from ggthemes - Miller_Stone
#c("#4F6980FF", "#849DB1FF", "#A2CEAAFF", "#638B66FF", 
 #"#BFBB60FF", "#F47942FF", "#FBB04EFF", "#B66353FF", 
  #"#D7CE9FFF", "#B9AA97FF", "#7E756DFF")
  #
category_labels <- setNames(
  paste0(
    trait_cat_freq$traitCategory,
    " (",
    round(trait_cat_freq$percMeasurement, 1),
    "%)"
  ),
  trait_cat_freq$traitCategory
)

circles <- circles %>%
  mutate(
    label_size = scales::rescale(
      radius,
      to = c(2, 7)
    )
  )

trait_clustered_bubble <- ggplot() +
  
  
  # Trait circles
  geom_circle(
    data = circles,
    aes(
      x0 = x,
      y0 = y,
      r = radius,
      fill = traitCategory
    ),
    colour = "white",
    linewidth = 0.4,
    alpha = 0.9
  ) +
  
  # Trait labels
  geom_text(
    data = subset(circles, percMeasurement >= 1.5),
    aes(
      x = x,
      y = y,
      label = paste0(
        trait_label_bubble,
        "\n",
        round(percMeasurement, 1),
        "%"
      ),
      size = label_size
    ),
    fontface = "bold",
    colour = "white",
    show.legend = FALSE
  ) +
  scale_size_identity()+
  
  scale_fill_manual(values = trait_cat_cols2,
                    labels = category_labels) +
  
  coord_equal() +
  
  theme_void() +
  
  theme(
    legend.position = "bottom",
  ) +
  
  labs(
    title = "Trait representation in CTD measurements",
    subtitle = "Bubble area proportional to the number of measurements"
  )


trait_clustered_bubble

ggsave(trait_clustered_bubble,
       filename = "trait_clustered_bubble.png",
       path = here("Output"),
       dpi = 300, width = 12.5, height = 7)

### ANOTHER TRY AGAIN
### x positions of the clusters
category_positions <- c(
  "Morphological" = 0,
  "Behavioral" = 40,
  "Life-history" = 70,
  "Physiological" = 90,
  "Phenological" = 95
)

# circle packing within each category
circles <- trait_freq_simplified_tree %>%
  group_by(traitCategory) %>%
  group_modify(~{
    
    packing <- circleProgressiveLayout(
      .x$n_measurements,
      sizetype = "area"
    )
    
    cbind(.x, packing)
    
  }) %>%
  ungroup() %>%
  mutate(
    x = x + category_positions[traitCategory],
    bubble_label = if_else(
      percMeasurement >= 2,
      paste0(trait, "\n", round(percMeasurement, 1), "%"),
      ""
    )
  )

ggplot(circles) +
  
  geom_circle(
    aes(
      x0 = x,
      y0 = y,
      r = radius,
      fill = traitCategory
    ),
    colour = "white",
    linewidth = 0.5,
    alpha = 0.9
  ) +
  
  geom_text(
    aes(
      x = x,
      y = y,
      label = bubble_label
    ),
    size = 3.5
  ) +
  
  geom_text(
    data = circles %>%
      group_by(traitCategory) %>%
      summarise(
        x = mean(x),
        y = max(y + radius) + 3,
        .groups = "drop"
      ),
    aes(
      x = x,
      y = y,
      label = traitCategory
    ),
    fontface = "bold",
    size = 5
  ) +
  
  coord_equal() +
  theme_void() +
  scale_fill_manual(values = trait_cat_cols)+
  
  theme(
    legend.position = "none"
  ) +
  
  labs(
    title = "Representation of trait measurements",
    subtitle = "Bubble area proportional to number of measurements"
  )
#### CLUSTER
#### 
cluster_widths <- circles %>%
  group_by(traitCategory) %>%
  summarise(
    cluster_radius = max(abs(x) + radius),
    .groups = "drop"
  )

spacing <- 5

cluster_widths <- cluster_widths %>%
  mutate(
    offset = cumsum(
      lag(2 * cluster_radius + spacing,
          default = 0)
    )
  )

circles <- circles %>%
  left_join(
    cluster_widths %>%
      select(traitCategory, offset),
    by = "traitCategory"
  ) %>%
  mutate(
    x = x + offset
  )

ggplot(circles) +
  
  geom_circle(
    aes(
      x0 = x,
      y0 = y,
      r = radius,
      fill = traitCategory
    ),
    colour = "white",
    linewidth = 0.5,
    alpha = 0.9
  ) +
  
  geom_text(
    aes(
      x = x,
      y = y,
      label = bubble_label
    ),
    size = 3.5
  ) +
  
  geom_text(
    data = circles %>%
      group_by(traitCategory) %>%
      summarise(
        x = mean(x),
        y = max(y + radius) + 3,
        .groups = "drop"
      ),
    aes(
      x = x,
      y = y,
      label = traitCategory
    ),
    fontface = "bold",
    size = 5
  ) +
  
  coord_equal() +
  theme_void() +
  scale_fill_manual(values = trait_cat_cols)+
  
  theme(
    legend.position = "none"
  ) +
  
  labs(
    title = "Representation of trait measurements",
    subtitle = "Bubble area proportional to number of measurements"
  )


category_centres <- data.frame(
  traitCategory = levels(trait_freq_simplified_tree$traitCategory),
  angle = seq(
    0,
    2*pi,
    length.out = nlevels(trait_freq_simplified_tree$traitCategory) + 1
  )[-1]
) %>%
  mutate(
    cx = 40 * cos(angle),
    cy = 40 * sin(angle)
  )

circles <- circles %>%
  left_join(
    category_centres,
    by = "traitCategory"
  ) %>%
  mutate(
    x = x + cx,
    y = y + cy
  )

ggplot(circles) +
  
  geom_circle(
    aes(
      x0 = x,
      y0 = y,
      r = radius,
      fill = traitCategory
    ),
    colour = "white",
    linewidth = 0.5,
    alpha = 0.9
  ) +
  
  geom_text(
    aes(
      x = x,
      y = y,
      label = bubble_label
    ),
    size = 3.5
  ) +
  
  geom_text(
    data = circles %>%
      group_by(traitCategory) %>%
      summarise(
        x = mean(x),
        y = max(y + radius) + 3,
        .groups = "drop"
      ),
    aes(
      x = x,
      y = y,
      label = traitCategory
    ),
    fontface = "bold",
    size = 5
  ) +
  
  coord_equal() +
  theme_void() +
  scale_fill_manual(values = trait_cat_cols)+
  
  theme(
    legend.position = "none"
  ) +
  
  labs(
    title = "Representation of trait measurements",
    subtitle = "Bubble area proportional to number of measurements"
  )+
facet_wrap(
  ~traitCategory,
  nrow = 1
)

### Lollipop plot of traits grouped by category
### 
ggplot(
  trait_freq_simplified_tree,
  aes(
    x = percMeasurement,
    y = reorder(trait, percMeasurement),
    colour = traitCategory
  )
) +
  geom_segment(
    aes(
      x = 0,
      xend = percMeasurement,
      yend = trait
    )
  ) +
  geom_point(size = 4)

ggplot(
  trait_freq_simplified_tree,
  aes(
    x = traitCategory,
    y = percMeasurement,
    fill = trait
  )
) +
  geom_col() +
  coord_polar()

### Alluvial / Sankey

# TAXONOMIC COVERAGE ANALYSIS
# 

taxo_freq <- measurement %>%
  count(taxonID, name = "n_measurements") %>%
  left_join(
    taxa %>%
      select(taxonID, scientificName, phylum),
    by = "taxonID"
  ) %>%
  mutate(
    percMeasurement = 100 * n_measurements / sum(n_measurements),
    label = paste0(round(percMeasurement, 1), "%")
  )

taxo_freq <- taxo_freq %>%
  mutate(
    taxonLabel = if_else(
      percMeasurement >= 1,
      scientificName,
      ""
    )
  )

taxo_freq <- taxo_freq %>%
  mutate(
    taxonLabel = if_else(
      percMeasurement >= 1,
      paste0(taxonLabel, "\n", label),
      ""
    )
  )

phylum_groups_cols <- c(
  "Bryozoa"    = "#FFBE7DFF",
  "Chlorophyta"    = "#8CD17DFF",
  "Mollusca"  = "#F28E2BFF",
  "Echinodermata"  = "#86BCB6FF",
  "Cnidaria"      = "#E15759FF",
  "Ochrophyta"   = "#B6992DFF",
  "Annelida" ="#9D7660FF", 
  "Porifera"= "#F1CE63FF",
  "Rhodophyta" = "#D37295FF", 
  "Chordata" = "#499894FF",
  "Foraminifera" = "#BAB0AC", 
  "Entoprocta" = "#79706E",
  "Arthropoda" = "#4E79A7" 
)

phylum_order <- taxo_freq %>%
  group_by(phylum) %>%
  summarise(
    totalPerc = sum(percMeasurement),
    .groups = "drop"
  ) %>%
  arrange(desc(totalPerc)) %>%
  pull(phylum)

taxo_freq <- taxo_freq %>%
  mutate(
    phylum = factor(
      phylum,
      levels = phylum_order
    )
  )

phylum_labels <- taxo_freq %>%
  group_by(phylum) %>%
  summarise(
    perc = round(sum(percMeasurement), 1),
    .groups = "drop"
  ) %>%
  mutate(
    legend_label = paste0(phylum, " (", perc, "%)")
  )

legend_labels <- setNames(
  phylum_labels$legend_label,
  phylum_labels$phylum
)


phylum_taxon_treemap <- ggplot(
  taxo_freq,
  aes(
    area = percMeasurement,
    fill = phylum,
    subgroup = phylum,
    label = taxonLabel
  )
) +
  geom_treemap(colour = "white", 
               linewidth = 0.3, 
               alpha =0.6) +
  geom_treemap_subgroup_border(
    colour = "black",
    linewidth = 1.2
  ) +
  geom_treemap_text(
    place = "centre",
    grow = T,
    reflow = T,
    colour = "black",
    min.size = 3,
    fontface = "italic"
  ) +
  scale_fill_manual(
    values = phylum_groups_cols,
    labels = legend_labels)+
  theme_minimal() +
  labs(
    title = "Taxonomic representation in CTD measurements",
    subtitle = "Labels shown only for taxa contributing ≥ 1% of all measurements"
  ) +
  guides(fill = guide_legend(title = "Phylum",
                             position = "right"))

phylum_taxon_treemap



ggsave(phylum_taxon_treemap,
       filename = "phylum_taxon_treemap.png",
       path = here("Output"),
       dpi = 300, width = 12.5, height = 7)

ggplot(
  taxo_freq,
  aes(
    area = percMeasurement,
    fill = phylum,
    subgroup = phylum,
    label = taxonLabel
  )
) +
  geom_treemap() +
  geom_treemap_subgroup_border(
    colour = "black",
    linewidth = 1.5
  ) +
  geom_treemap_subgroup_text(
    place = "topleft",
    grow = F,
    colour = "black",
    fontface = "bold"
  ) +
  geom_treemap_text(
    place = "bottom",
    grow = T,
    reflow = F,
    colour = "white",
    min.size = 3,
    fontface = "italic"
  ) +
  scale_fill_manual(
    values = phylum_groups_cols
  ) +
  theme_minimal() +
  labs(
    title = "Taxonomic representation in CTD measurements",
    subtitle = "Labels shown only for taxa contributing ≥ 1% of all measurements"
  )


# TRAITS AND MODALITIES MAPPING
# 

trait_sources <- traits %>%
  mutate(
    source = case_when(
      str_detect(traitURI, "lifewatch.eu/thesauri/traits") ~ "Trait thesaurus",
      traitURI == "Not available" ~ "CTD",
      TRUE ~ "Other"
    )
  )

trait_source_summary <- trait_sources %>%
  count(source, name = "n_traits") %>%
  mutate(
    perc_traits = round(
      100 * n_traits / sum(n_traits),
      1
    )
  ) %>%
  arrange(desc(n_traits))

modality_sources <- modality %>%
  mutate(
    source = case_when(
      str_detect(modalityURI, "lifewatch.eu/thesauri/traits") ~ "Trait thesaurus",
      modalityURI == "Not available" ~ "CTD",
      TRUE ~ "Other"
    )
  )

modality_sources_summary <- modality_sources %>%
  count(source, name = "n_traits") %>%
  mutate(
    perc_traits = round(
      100 * n_traits / sum(n_traits),
      1
    )
  ) %>%
  arrange(desc(n_traits))

library(gt)

source_summary <- bind_rows(
  trait_source_summary %>%
    select(source, n_traits) %>%
    mutate(type = "Trait"),
  
  modality_sources_summary %>%
    select(source, n_traits) %>%
    mutate(type = "Modality")
) %>%
  pivot_wider(
    names_from = source,
    values_from = n_traits
  )

# Add total row
source_summary <- bind_rows(
  source_summary,
  source_summary %>%
    summarise(
      type = "Total",
      across(-type, sum)
    )
)

source_summary %>%
  gt(rowname_col = "type") %>%
  cols_label(
    `Trait thesaurus` = "Trait thesaurus",
    CTD = "CTD",
    Other = "Other"
  ) %>%
  tab_header(
    title = md("**Source of trait terms and modalities**")
  ) %>%
  cols_align(
    align = "center",
    columns = everything()
  ) %>%
  fmt_number(
    columns = everything(),
    decimals = 0
  )

# HEATMAP
# 
## Heatmap with number of measurements (raw counts)

trait_phylum_freq <- measurement %>%
  select(observationID, trait) %>%
  left_join(
    observation %>%
      select(observationID, taxonID),
    by = "observationID"
  ) %>%
  left_join(
    taxa %>%
      select(taxonID, phylum),
    by = "taxonID"
  ) %>%
  left_join(
    traits %>%
      select(trait, traitCategory),
    by = "trait"
  ) %>%
  count(
    traitCategory,
    trait,
    phylum,
    name = "n_measurements"
  )

trait_order <- trait_freq %>%
  arrange(desc(n_measurements)) %>%
  pull(trait)

trait_phylum_freq <- trait_phylum_freq %>%
  mutate(
    trait = factor(
      trait,
      levels = rev(trait_order)
    )
  )


ggplot(
  trait_phylum_freq,
  aes(
    x = phylum,
    y = trait,
    fill = n_measurements
  )
) +
  geom_tile(
    colour = "white"
  ) +
  facet_grid(
    traitCategory ~ .,
    scales = "free_y",
    space = "free_y"
  ) +
  scale_fill_viridis_c(
    trans = "sqrt",
    option = "C"
  ) +
  theme_bw() +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    ),
    strip.text.y = element_text(
      angle = 0,
      face = "bold"
    )
  ) +
  labs(
    x = "Phylum",
    y = NULL,
    fill = "# measurements"
  )


## Heatmap with %
## 
trait_phylum_freq <- trait_phylum_freq %>%
  group_by(trait) %>%
  mutate(
    perc_trait = 100 * n_measurements / sum(n_measurements)
  ) %>%
  ungroup()

trait_phylum_freq %<>%
  mutate(trait = 
           case_when(
             trait == "Body shape taxon-specific (categorical restricted)" ~ 
               paste0("Body shape taxon-specific"),
             trait == "Body shape verbatim (categorical unrestricted)" ~ 
               paste0("Body shape verbatim"),
             TRUE ~ trait
           )
  )

trait_phylum_heatmap <- ggplot(
  trait_phylum_freq,
  aes(
    x = phylum,
    y = trait,
    fill = perc_trait
  )
) +
  geom_tile(colour = "white") +
  facet_grid(
    traitCategory ~ .,
    scales = "free_y",
    space = "free_y",
    switch = "y"
  ) +
  scale_fill_viridis_c(
    name = "% within trait"
  )+
  geom_text(
    aes(
      label = ifelse(
        n_measurements > 0,
        n_measurements,
        ""
      )
    ),
    size = 2.7
  )+
  scale_x_discrete(position = "top")+
  theme(
    axis.text.x.top = element_text(
      angle = 45,
      hjust = -0.1
    ),
    strip.placement = "outside",
    strip.text.y.left = element_text(
      angle = 0,
      face = "bold",
      hjust = 1
    )
  )+
  xlab("Phylum")+
  ylab("Trait")+
  guides(fill = guide_legend(title = "Within trait coverage (%)",
                             position = "bottom"))

trait_phylum_heatmap

ggsave(trait_phylum_heatmap,
       filename = "trait_phylum_heatmap.png",
       path = here("Output"),
       dpi = 300, width = 7, height = 12)


# Normalize measurements per 
# 
trait_phylum_freq <- measurement %>%
  select(observationID, trait) %>%
  left_join(
    observation %>%
      select(observationID, taxonID),
    by = "observationID"
  ) %>%
  left_join(
    taxa %>%
      select(taxonID, phylum),
    by = "taxonID"
  ) %>%
  left_join(
    traits %>%
      select(trait, traitCategory),
    by = "trait"
  ) %>%
  count(
    traitCategory,
    trait,
    phylum,
    name = "n_measurements"
  ) %>%
  group_by(phylum) %>%
  mutate(
    perc_phylum = 100 * n_measurements / sum(n_measurements)
  ) %>%
  ungroup()

ggplot(
  trait_phylum_freq,
  aes(
    x = phylum,
    y = trait,
    fill = perc_phylum
  )
) +
  geom_tile(
    colour = "white"
  ) +
  facet_grid(
    traitCategory ~ .,
    scales = "free_y",
    space = "free_y"
  ) +
  scale_fill_viridis_c(
    option = "C",
    name = "% within phylum"
  ) +
  theme_bw() +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    ),
    strip.text.y = element_text(
      angle = 0,
      face = "bold"
    )
  ) +
  labs(
    x = "Phylum",
    y = NULL
  )
