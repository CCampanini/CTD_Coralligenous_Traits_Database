
# LOAD LIBRARIES

## Setup and data wrangling
library(here)
library(dplyr)
library(purrr)
library(ggplot2)
library(readxl)   # to import excel data sets
library(magrittr)
library(stringr) #many data wrangling functions
library(readxl)

library(readr)

files <- list.files(
  path = here("CTD_Data"),
  pattern = "^CTD_.*\\.csv$",
  full.names = TRUE
)

ctd <- setNames(
  lapply(files, read_csv2, show_col_types = FALSE),
  gsub("\\.csv$", "",
       gsub("^CTD_", "", basename(files)))
)

for (f in files) {
  
  obj_name <- basename(f) |>
    sub("^CTD_", "", x = _) |>
    sub("\\.csv$", "", x = _)
  
  assign(
    obj_name,
    read.csv2(f),
    envir = .GlobalEnv
  )
}

rm(files, f, obj_name)

# Clean taxa
# 


# Taxonomic validation
# 
# Check scientificName are accepted
library(worrms)

safe_worms <- possibly( # Wrap a function to return a value instead of an error
  wm_records_name,
  otherwise = NULL
)

worms_check <- taxa %>%
  distinct(scientificName) %>%
  mutate(
    worms = map(scientificName, safe_worms)
  )

worms_check

rm(worms_check)

# Check that that scientificName and taxonID reflect scientificName and aphiaID in Worms
# 

taxa_check <- taxa %>%
  mutate(
    worms_query = case_when(
      str_detect(scientificName,
                 "\\s+spp?\\.?$") ~ word(scientificName, 1),
      TRUE ~ scientificName
    ),
    worms = map(worms_query, safe_worms)
  )

rm(taxa_check)

# OBSERVATION
# 
# Clean empty rows
observation %<>%
  filter(!if_all(everything(), ~ is.na(.) | . == ""))

# Check for taxonomic inconsistencies

# Mismatches (cases where the same scientificName is associated with a different taxonID in observation than in taxa)

mismatches <- observation %>%
  select(observationID, scientificName, taxonID) %>%
  left_join(
    taxa %>% select(scientificName, taxonID_expected = taxonID),
    by = "scientificName"
  ) %>%
  filter(taxonID != taxonID_expected)

mismatches

rm(mismatches)

# Scientific names missing from taxa
missing_names <- observation %>%
  filter(!scientificName %in% taxa$scientificName) %>%
  select(observationID, scientificName, taxonID)

missing_names

missing_names_filtered <- missing_names %>%
  filter(
    !grepl(
      "\\bsp\\.?\\b|\\bspp\\.?\\b|\\bcf\\.?\\b|\\baff\\.?\\b|\\bgr\\.?\\b",
      scientificName,
      ignore.case = TRUE
    )
  )

missing_names_filtered

rm(missing_names, missing_names_filtered)

# taxonIDs missing from taxa
# 
missing_taxonIDs <- observation %>%
  filter(!taxonID %in% taxa$taxonID) %>%
  select(observationID, scientificName, taxonID)

missing_taxonIDs

rm(missing_taxonIDs)

# Check whether the same taxonID is linked to a different scientificName

taxon_check <- observation %>%
  select(observationID, scientificName_obs = scientificName, taxonID) %>%
  left_join(
    taxa %>%
      select(taxonID, scientificName_taxa = scientificName),
    by = "taxonID"
  ) %>%
  filter(scientificName_obs != scientificName_taxa)

taxon_check

#Check for duplicates in observationID
duplicates <- unique(
  observation$observationID[
    duplicated(observation$observationID)
  ]
)

observation[observation$observationID %in% duplicates, ]

observation %>%
  count(observationID, sort = TRUE) %>%
  filter(n > 1)

rm(duplicates)

# Check for missing IDs in observationID

ids <- sort(unique(as.numeric(observation$observationID)))

missing_ids <- setdiff(
  seq(min(ids), max(ids)),
  ids
)

missing_ids

# Check observations with the same Location, Taxa and Resource

observation %>%
add_count(location_id, resourceID, scientificName, name = "n") %>%
  filter(n > 1) %>%
  arrange(location_id, resourceID, scientificName)


putative_dups <- observation %>%
  group_by(location_id, resourceID, scientificName) %>%
  filter(n() > 1) %>%
  filter(location_id != 0) %>%
  arrange(location_id, resourceID, scientificName, observationID)

putative_dups

rm(putative_dups)


# MEASUREMENT TABLE
# 

# 
# Clean empty rows
measurement %<>%
  filter(!if_all(everything(), ~ is.na(.) | . == ""))

# Check for taxonomic inconsistencies

# Mismatches (cases where the same scientificName is associated with a different taxonID in measurement than in taxa)

mismatches <- measurement %>%
  select(observationID, scientificName, taxonID) %>%
  left_join(
    taxa %>% select(scientificName, taxonID_expected = taxonID),
    by = "scientificName"
  ) %>%
  filter(taxonID != taxonID_expected)

mismatches

rm(mismatches)

# Scientific names missing from taxa
missing_names <- measurement %>%
  filter(!scientificName %in% taxa$scientificName) %>%
  select(measurementID, scientificName, taxonID)

missing_names

missing_names_filtered <- missing_names %>%
  filter(
    !grepl(
      "\\bsp\\.?\\b|\\bspp\\.?\\b|\\bcf\\.?\\b|\\baff\\.?\\b|\\bgr\\.?\\b",
      scientificName,
      ignore.case = TRUE
    )
  )

missing_names_filtered

rm(missing_names, missing_names_filtered)

# taxonIDs missing from taxa
# 
missing_taxonIDs <- measurement %>%
  filter(!taxonID %in% taxa$taxonID) %>%
  select(observationID, scientificName, taxonID)

missing_taxonIDs

rm(missing_taxonIDs)

# Check whether the same taxonID is linked to a different scientificName

taxon_check <- measurement %>%
  select(measurementID, observationID, scientificName_obs = scientificName, taxonID) %>%
  left_join(
    taxa %>%
      select(taxonID, scientificName_taxa = scientificName),
    by = "taxonID"
  ) %>%
  filter(scientificName_obs != scientificName_taxa)

taxon_check

#Check for duplicates in measurementID
duplicates <- unique(
  measurement$measurementID[
    duplicated(measurement$measurementID)
  ]
)

measurement[measurement$measurementID %in% duplicates, ]

measurement %>%
  count(measurementID, sort = TRUE) %>%
  filter(n > 1)

rm(duplicates)

# Check for missing IDs in measurementID

ids <- sort(unique(as.numeric(measurement$measurementID)))

missing_ids <- setdiff(
  seq(min(ids), max(ids)),
  ids
)

missing_ids

# Check for measurements with no observationID ("orphan" measurements)

which(is.na(measurement$observationID))

measurement %>%
  filter(is.na(observationID))

setdiff(observation$observationID, measurement$observationID)

setdiff(measurement$observationID, observation$observationID)

# Check that each observation and associated measurements share the same taxon
# 
name_mismatch <- measurement %>%
  select(observationID, scientificName_measurement = scientificName) %>%
  left_join(
    observation %>%
      select(observationID,
             scientificName_observation = scientificName),
    by = "observationID"
  ) %>%
  filter(scientificName_measurement != scientificName_observation)

name_mismatch


# context TABLE
# 

# 
# Clean empty rows
context %<>%
  filter(!if_all(everything(), ~ is.na(.) | . == ""))

# Check for taxonomic inconsistencies

# Mismatches (cases where the same scientificName is associated with a different taxonID in context than in taxa)

mismatches <- context %>%
  select(observationID, scientificName, taxonID) %>%
  left_join(
    taxa %>% select(scientificName, taxonID_expected = taxonID),
    by = "scientificName"
  ) %>%
  filter(taxonID != taxonID_expected)

mismatches

rm(mismatches)

# Scientific names missing from taxa
missing_names <- context %>%
  filter(!scientificName %in% taxa$scientificName) %>%
  select(contextID, scientificName, taxonID)

missing_names

missing_names_filtered <- missing_names %>%
  filter(
    !grepl(
      "\\bsp\\.?\\b|\\bspp\\.?\\b|\\bcf\\.?\\b|\\baff\\.?\\b|\\bgr\\.?\\b",
      scientificName,
      ignore.case = TRUE
    )
  )

missing_names_filtered

rm(missing_names, missing_names_filtered)

# taxonIDs missing from taxa
# 
missing_taxonIDs <- context %>%
  filter(!taxonID %in% taxa$taxonID) %>%
  select(observationID, scientificName, taxonID)

missing_taxonIDs

rm(missing_taxonIDs)

# Check whether the same taxonID is linked to a different scientificName

taxon_check <- context %>%
  select(contextID, observationID, scientificName_obs = scientificName, taxonID) %>%
  left_join(
    taxa %>%
      select(taxonID, scientificName_taxa = scientificName),
    by = "taxonID"
  ) %>%
  filter(scientificName_obs != scientificName_taxa)

taxon_check

#Check for duplicates in contextID
duplicates <- unique(
  context$contextID[
    duplicated(context$contextID)
  ]
)

context[context$contextID %in% duplicates, ]

context %>%
  count(contextID, sort = TRUE) %>%
  filter(n > 1)

rm(duplicates)

# Check for missing IDs in contextID

ids <- sort(unique(as.numeric(context$contextID)))

missing_ids <- setdiff(
  seq(min(ids), max(ids)),
  ids
)

missing_ids

# Check contexts with the same Location, Taxa and Resource

context %>%
  add_count(scientificName, location, context, contextValue, name = "n") %>%
  filter(n > 1) %>%
  arrange(scientificName, location, context, contextValue)


putative_dups <- context %>%
  group_by(scientificName, location, context, contextValue, valueType) %>%
  filter(n() > 1) %>%
  arrange(scientificName, location, context, contextValue, valueType, observationID, contextID)

putative_dups

rm(putative_dups)


# Check for contexts with no observationID ("orphan" contexts)

which(is.na(context$observationID))

context %>%
  filter(is.na(observationID))

setdiff(context$observationID, observation$observationID)

# Check that each observation and associated contexts share the same taxon
# 
name_mismatch <- context %>%
  select(observationID, scientificName_context = scientificName) %>%
  left_join(
    observation %>%
      select(observationID,
             scientificName_observation = scientificName),
    by = "observationID"
  ) %>%
  filter(scientificName_context != scientificName_observation)

name_mismatch


# Check mismatches between taxonID and originalaphiaID
# 
aphia_mismatch <- observation %>%
  select(observationID, taxonID, originalAphiaID, scientificName) %>%
  left_join(
    taxa %>%
      select(taxonID, scientificNameID),
    by = "taxonID"
  ) %>%
  filter(
    !is.na(originalAphiaID),
    !is.na(scientificNameID),
    originalAphiaID != scientificNameID
  )

aphia_mismatch


# RESOURCES
# 
# Resource-observation association


# Count primary uses
primary_counts <- observation %>%
  count(resourceID, name = "n_primary")

# Count secondary uses
secondary_counts <- observation %>%
  filter(!is.na(secondaryResourceID), secondaryResourceID != "") %>%
  count(secondaryResourceID, name = "n_secondary")

# Add counts to resource table
resource <- resource %>%
  mutate(resourceID = as.character(resourceID)) %>%
  left_join(primary_counts, by = "resourceID") %>%
  left_join(
    secondary_counts,
    by = c("resourceID" = "secondaryResourceID")
  ) %>%
  mutate(
    n_primary = coalesce(n_primary, 0L),
    n_secondary = coalesce(n_secondary, 0L)
  )


# Find orphan resources
# 
resource_unused <- resource %>%
  filter(n_primary == 0 & n_secondary == 0)

resource_unused

# TRAIT CLEANING
# 
# 

setdiff(traits$trait, modality$trait)

setdiff(modality$trait, traits$trait)

setdiff(traits$trait, measurement$trait)

setdiff(measurement$trait, traits$trait)



# Check for traits in measurement that are missing from trait table
# 
missing_traits <- measurement %>%
  filter(!trait %in% traits$trait) %>%
  distinct(trait)

missing_traits

rm(missing_traits)

# Fill missing traitID in measurement table

measurement <- measurement %>%
  left_join(
    traits %>%
      select(trait, traitID_from_trait = traitID),
    by = "trait"
  ) %>%
  mutate(
    traitID = ifelse(
      is.na(traitID) | traitID == "",
      traitID_from_trait,
      traitID
    )
  ) %>%
  select(-traitID_from_trait)


traitID_mismatches <- measurement %>%
  left_join(
    traits %>%
      select(trait, expected_traitID = traitID),
    by = "trait"
  ) %>%
  filter(
    !is.na(expected_traitID),
    traitID != expected_traitID
  )

traitID_mismatches


# Trait measurement summary
# 
measurement %>%
left_join(
  traits %>%
    select(trait, expected_traitID = traitID),
  by = "trait"
) %>%
  summarise(
    n_measurements = n(),
    missing_trait_match = sum(is.na(expected_traitID)),
    missing_traitID = sum(is.na(traitID)),
    traitID_mismatches = sum(
      !is.na(expected_traitID) &
        !is.na(traitID) &
        traitID != expected_traitID
    )
  )

# LOCATION  CLEANING
# 
# 

setdiff(location$locationID, observation$locationID)

setdiff(observation$locationID, location$locationID)

missing_locationID <- observation %>%
  filter(!locationID %in% location$locationID)

missing_locationID

# Check for traits in measurement that are missing from trait table
# 
missing_location <- observation %>%
  filter(!location %in% location$location) %>%
  distinct(location)

missing_location

rm(missing_traits)

# Fill missing traitID in measurement table

measurement <- measurement %>%
  left_join(
    traits %>%
      select(trait, traitID_from_trait = traitID),
    by = "trait"
  ) %>%
  mutate(
    traitID = ifelse(
      is.na(traitID) | traitID == "",
      traitID_from_trait,
      traitID
    )
  ) %>%
  select(-traitID_from_trait)


traitID_mismatches <- measurement %>%
  left_join(
    traits %>%
      select(trait, expected_traitID = traitID),
    by = "trait"
  ) %>%
  filter(
    !is.na(expected_traitID),
    traitID != expected_traitID
  )

traitID_mismatches


# Trait measurement summary
# 
measurement %>%
  left_join(
    traits %>%
      select(trait, expected_traitID = traitID),
    by = "trait"
  ) %>%
  summarise(
    n_measurements = n(),
    missing_trait_match = sum(is.na(expected_traitID)),
    missing_traitID = sum(is.na(traitID)),
    traitID_mismatches = sum(
      !is.na(expected_traitID) &
        !is.na(traitID) &
        traitID != expected_traitID
    )
  )

# Check  modalities for restricted categorical traits in the measurement table
# 

cat_restricted <- measurement %>%
  inner_join(
    traits %>%
      filter(dataType == "categorical restricted") %>%
      select(trait),
    by = "trait"
  )

invalid_modalities <- cat_restricted %>%
  filter(!traitValue %in% modality$modality) %>%
  select(observationID, measurementID, trait, traitValue)

invalid_modalities



# Check  modalities for restricted categorical traits in the measurement table
# 

cat_restricted <- measurement %>%
  inner_join(
    traits %>%
      filter(dataType == "categorical restricted") %>%
      select(trait),
    by = "trait"
  )

invalid_modalities <- cat_restricted %>%
  filter(!traitValue %in% modality$modality) %>%
  select(observationID, measurementID, trait, traitValue)

invalid_modalities

# MEASUREMENT DUPLICATES
# 
# 
# Check measurements with the same Location, Taxa and Resource

measurement %>%
  add_count(scientificName, trait, traitValue, name = "n") %>%
  filter(n > 1) %>%
  arrange(scientificName, trait, traitValue)


putative_dups <- measurement %>%
  group_by(scientificName, trait, traitValue, valueType) %>%
  filter(n() > 1) %>%
  arrange(scientificName, trait, traitValue, valueType, observationID, measurementID)

putative_dups

rm(putative_dups)


# add identificationQualifier to observation
# 

observation <- observation %>%
  left_join(
    taxa %>%
      select(
        taxonID,
        taxaScientificName = scientificName,
        identificationQualifier
      ),
    by = "taxonID"
  )

observation_name_mismatch <- observation %>%
  filter(scientificName != taxaScientificName) %>%
  select(taxonID, 
         scientificName, originalTaxonNameInResource, originalAphiaID, 
         taxaScientificName, identificationQualifier)

observation <- observation %>%
  select(
    -scientificName
  ) %>%
  rename(
    scientificName = taxaScientificName
  ) %>%
  relocate(
    scientificName,
    identificationQualifier,
    .after = 3
  )

# add identificationQualifier to measurement
# 

measurement <- measurement %>%
  left_join(
    taxa %>%
      select(
        taxonID,
        taxaScientificName = scientificName,
        identificationQualifier
      ),
    by = "taxonID"
  )

measurement_name_mismatch <- measurement %>%
  filter(scientificName != taxaScientificName) %>%
  select(taxonID, 
         scientificName, 
         taxaScientificName, identificationQualifier)

measurement <- measurement %>%
  select(
    -scientificName
  ) %>%
  rename(scientificName = taxaScientificName
  ) %>%
  relocate(
    scientificName,
    identificationQualifier,
    .after = 3
  )

# add identificationQualifier to context
# 

context <- context %>%
  left_join(
    taxa %>%
      select(
        taxonID,
        taxaScientificName = scientificName,
        identificationQualifier
      ),
    by = "taxonID"
  )

context_name_mismatch <- context %>%
  filter(scientificName != taxaScientificName) %>%
  select(taxonID, 
         scientificName, 
         taxaScientificName, identificationQualifier)

context <- context %>%
  select(
    -scientificName
  ) %>%
  rename(
    scientificName = taxaScientificName
  ) %>%
  relocate(
    scientificName,
    identificationQualifier,
    .after = 3
  )

rm(observation_name_mismatch, measurement_name_mismatch, context_name_mismatch)
