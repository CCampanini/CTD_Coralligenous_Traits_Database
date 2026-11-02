# CTD ANALYSIS

## Load libraries

```{r, show = F}
library(here)
library(dplyr)
library(ggplot2)
library(readxl)   # to import excel data sets
library(magrittr)
library(stringr) #many data wrangling functions
library(readxl)
```

## Load data

```{r}
ctd <- read_excel(here("Analysis","CTD.xlsx"))
locations <- read_excel(here("Analysis","SHARED.xlsx"), sheet = "Location")
taxa <- read_excel(here("Analysis","SHARED.xlsx"), sheet = "Taxon")
```
locations %<>% tidyr::drop_na(location_name)
taxa %<>% tidyr::drop_na(phylum)

str(ctd)


# 



count_columns <- ctd %<>%
  filter(trait_category != "contextual") %>%
  select(specie_name, location_name, trait_name, trait_category)
  
count_columns[,] <- lapply(count_columns[,], as.factor)

count_results <- list()

for (col_name in colnames(count_columns)) {
  counts <- count(count_columns, !!sym(col_name))
  
  count_results[[col_name]] <- counts
  
  colnames(count_results[[col_name]]) <- c(col_name, "Count")
  
  count_results[[col_name]] %<>% 
    filter(
      if_all(.cols = everything(), ~ !grepl("notapp", .x))
    ) %>%
    # delete rows with "notapp" 
    tidyr::drop_na()
  
  count_results[[col_name]] %<>%
    mutate(Percentage= round(Count / sum(Count) * 100,2))
}

rm(col_name, counts)


# Create treemaps charts

treemap_func = function(dat,var) {
  ggplot(dat,
         aes(area=Count,
             fill=.data[[var]],
             line = "black",
             label=paste0(.data[[var]], 
                          " \n ",Percentage,"%"))
  )+ 
    treemapify::geom_treemap(layout = "squarified")+ 
    treemapify::geom_treemap_text(place = "centre",
                                  size = 20)+
    labs(title = var)+
    theme(plot.title = element_text(hjust = 0.5, size= 20),
          legend.position = "none")
  
}

treemap_counts <- list()

for (col_name in colnames(count_columns[,])) {
  
  treemap_counts[[col_name]] <- treemap_func(dat= count_results[[col_name]], var = col_name)
  
}


ggplot(count_results[[1]],
       aes(area=Count,
           fill=specie_name,
           line = "black",
           label=paste0(specie_name, 
                        " \n ",Percentage,"%"))
)+ 
  treemapify::geom_treemap(layout = "squarified")+ 
  treemapify::geom_treemap_text(place = "centre", 
                                fontface = "italic",
                                size = 20)+
  labs(title = var)+
  theme(plot.title = element_text(hjust = 0.5, size= 20),
        legend.position = "none")
  paletteer:: scale_fill_paletteer_d("ggthemes::Tableau_20")


treemap_counts[[4]]+
  scale_fill_brewer(palette = "Spectral")

treemap_counts[[3]]+
  scale_fill_brewer(palette = "Spectral")

# LOCATION

## Clean data
locations %<>%
filter(-is.na(location_id)) # remove purely taxonomic studies


# PHYLA

taxa %<>%
  rename(specie_name = master_species)

phylum_coverage <- dplyr::inner_join(ctd, taxa, by=specie_name)

phylum_coverage <- merge(ctd, taxa[, c("specie_name", "phylum")], by="specie_name")


count_columns <- phylum_coverage %<>%
  filter(trait_category != "contextual") %>%
  select(specie_name, location_name, trait_name, trait_category, phylum)

count_columns[,] <- lapply(count_columns[,], as.factor)

count_results <- list()

for (col_name in colnames(count_columns)) {
  counts <- count(count_columns, !!sym(col_name))
  
  count_results[[col_name]] <- counts
  
  colnames(count_results[[col_name]]) <- c(col_name, "Count")
  
  count_results[[col_name]] %<>% 
    filter(
      if_all(.cols = everything(), ~ !grepl("notapp", .x))
    ) %>%
    # delete rows with "notapp" 
    tidyr::drop_na()
  
  count_results[[col_name]] %<>%
    mutate(Percentage= round(Count / sum(Count) * 100,2))
}

rm(col_name, counts)


# Create treemaps charts

treemap_func = function(dat,var) {
  ggplot(dat,
         aes(area=Count,
             fill=.data[[var]],
             line = "black",
             label=paste0(.data[[var]], 
                          " \n ",Percentage,"%"))
  )+ 
    treemapify::geom_treemap(layout = "squarified")+ 
    treemapify::geom_treemap_text(place = "centre",
                                  size = 20)+
    labs(title = var)+
    theme(plot.title = element_text(hjust = 0.5, size= 20),
          legend.position = "none")
  
}

treemap_counts <- list()

for (col_name in colnames(count_columns[,])) {
  
  treemap_counts[[col_name]] <- treemap_func(dat= count_results[[col_name]], var = col_name)
  
}


treemap_counts[[5]]+
  paletteer:: scale_fill_paletteer_d("ggthemes::Classic_Cyclic")

treemap_counts[[4]]+
  scale_fill_brewer(palette = "Spectral")

treemap_counts[[3]]
  paletteer:: scale_fill_paletteer_d("ggthemes::Tableau_20")
  
  
# Trait
  
# Merge substrate combination with less than 3% and recalculate Count and Percentages
  trait <- count_results[[3]] %>%
    mutate(trait_name = if_else(Percentage < 3, "Other trait", trait_name)) %>%
    group_by(trait_name) %>%
    select(-Percentage) %>%
    summarise(
      Count = sum(Count)) %>%
    mutate(Percentage = round(Count / sum(Count) * 100,1)
    )
  
  
ggplot(trait, aes(y= reorder(trait_name, Percentage), x = Percentage, fill = trait_name))+
  geom_bar(stat = "identity")+
  theme_minimal()+
  theme(legend.position = "none")+
  scale_fill_brewer(palette = "Paired")


trait %<>%
  mutate(
    trait_name = case_when(trait_name == "Body form (taxon-specific, categorical restricted)" ~ "Body form (taxon-specific)",
                      TRUE ~ trait_name))

ggplot(trait, aes(y= reorder(trait_name, Percentage), x = Count, fill = trait_name))+
  geom_bar(stat = "identity")+
  theme_minimal()+
  theme(legend.position = "none",
        axis.text = element_text(size = 12),
        axis.title = element_text(size = 14))+
  paletteer:: scale_fill_paletteer_d("ggthemes::Miller_Stone")+
  labs(x = "Trait measurements", y= "Trait")+
  geom_text(
      aes(label = paste0(round(Percentage, 0), "%")),
      position = position_stack(vjust = 0.5),
      color = "white",
      size = 3.5, fontface = "bold"
    )


count_results[[4]]  


# Data wrangling to obtain 

obs <- ctd %>%
  select(observation_id, user_id, specie_name, species_internal_id,
         location_id,location_name,location_conf_type_id,latitude,longitude,
         location_confidence, location_conf_type_id, notes, habitat)

obs %<>% distinct(.keep_all = TRUE)


length(unique(obs$observation_id[duplicated(obs$observation_id)]))
