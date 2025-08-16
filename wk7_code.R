# This file does basic named entity recognition on Around the World in 80 Days
#
# Author: Ashley Dennis-Henderson
# Last Modified: July 2025

## Load Libraries ----

pacman::p_load(tidyverse, tidytext, nametagger, entity, spacyr)


## Load Data ----

data <- read.csv("around_world_80_days.csv") %>% select(-X)


## Set Graph Theme ----

theme_set(theme_bw() + theme(axis.title.y = element_text(vjust = +3), axis.title.x = element_text(vjust = -0.75)))  # Set the theme for all graphs


## NER: entity ----

# For first chapter:

locations <- location_entity(data[1,2])

people <- person_entity(data[1,2])

organisations <- organization_entity(data[1,2])

dates <- date_entity(data[1,2])

money <- money_entity(data[1,2])

# For all chapters:

locations_all <- location_entity(data$text)

people_all <- person_entity(data$text)

organisations_all <- organization_entity(data$text)

dates_all <- date_entity(data$text)

money_all <- money_entity(data$text)

## NER: nametagger ----

dir.create("models")

nametagger_model <- nametagger_download_model("english-conll-140408", model_dir = "models")

place_count_nametagger <- predict(nametagger_model, data$text, split = " ")

place_count_nametagger %>% 
  dplyr::filter(entity == "B-LOC") %>%
  count(term) %>%
  arrange(desc(n)) %>%
  head(10)

place_count_nametagger %>% 
  dplyr::filter(entity == "B-PER") %>%
  count(term) %>%
  arrange(desc(n)) %>%
  head(10)



