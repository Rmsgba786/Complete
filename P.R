---
  title: "Analysis of U.S. Severe Weather Events: Health and Economic Impact"
author: "Your Name"
date: "`r format(Sys.time(), '%B %d, %Y')`"
output:
  html_document:
  toc: true
toc_float: true
number_sections: false
---
  
  ```{r setup, include=FALSE}
# Set global options for R Markdown
knitr::opts_chunk$set(echo = TRUE, warning = FALSE, message = FALSE, cache = TRUE)

# Load required libraries, installing them if necessary
if (!requireNamespace("dplyr", quietly = TRUE)) {
  install.packages("dplyr")
}
if (!requireNamespace("ggplot2", quietly = TRUE)) {
  install.packages("ggplot2")
}
if (!requireNamespace("tidyr", quietly = TRUE)) {
  install.packages("tidyr")
}
library(dplyr)
library(ggplot2)
library(tidyr)

# Define the URL for the storm data
file_url <- "[https://d396qusza40orc.cloudfront.net/repdata%2Fdata%2FStormData.csv.bz2](https://d396qusza40orc.cloudfront.net/repdata%2Fdata%2FStormData.csv.bz2)"
data_file <- "StormData.csv.bz2"

# Download the file if it does not exist locally
if (!file.exists(data_file)) {
  download.file(file_url, data_file, method = "curl")
}

# Read the data into a dataframe
storm_data <- read.csv(data_file, stringsAsFactors = FALSE)

# Select only the columns needed for the analysis to reduce processing time
storm_data_clean <- storm_data %>%
  select(EVTYPE, FATALITIES, INJURIES, PROPDMG, PROPDMGEXP, CROPDMG, CROPDMGEXP)

storm_data_clean$EVTYPE <- toupper(storm_data_clean$EVTYPE)
storm_data_clean$EVTYPE <- gsub("[[:punct:]]", " ", storm_data_clean$EVTYPE)
storm_data_clean$EVTYPE <- trimws(storm_data_clean$EVTYPE)

# Basic aggregation of similar event types for cleaner results
storm_data_clean <- storm_data_clean %>%
  mutate(
    EVTYPE = case_when(
      grepl("TORNADO", EVTYPE) ~ "TORNADO",
      grepl("HAIL", EVTYPE) ~ "HAIL",
      grepl("FLOOD", EVTYPE) ~ "FLOOD",
      grepl("LIGHTNING", EVTYPE) ~ "LIGHTNING",
      grepl("HURRICANE|TYPHOON", EVTYPE) ~ "HURRICANE/TYPHOON",
      grepl("STORM SURGE", EVTYPE) ~ "STORM SURGE",
      grepl("WINTER STORM|SNOW|BLIZZARD", EVTYPE) ~ "WINTER STORM/SNOW",
      grepl("HEAT", EVTYPE) ~ "HEAT",
      grepl("FIRE", EVTYPE) ~ "WILD/FOREST FIRE",
      TRUE ~ EVTYPE
    )
  )

# Function to convert the damage exponent to a numeric multiplier
get_multiplier <- function(exp) {
  exp <- toupper(exp)
  multiplier <- 1
  if (exp %in% c("H")) multiplier <- 10^2  # Hundred
  if (exp %in% c("K")) multiplier <- 10^3  # Thousand
  if (exp %in% c("M")) multiplier <- 10^6  # Million
  if (exp %in% c("B")) multiplier <- 10^9  # Billion
  return(multiplier)
}

# Apply the multiplier to calculate the final damage amounts
storm_data_processed <- storm_data_clean %>%
  mutate(
    # Get numeric multiplier for property damage
    prop_multiplier = sapply(PROPDMGEXP, get_multiplier),
    # Get numeric multiplier for crop damage
    crop_multiplier = sapply(CROPDMGEXP, get_multiplier),
    # Calculate total property damage in USD
    prop_damage_usd = PROPDMG * prop_multiplier,
    # Calculate total crop damage in USD
    crop_damage_usd = CROPDMG * crop_multiplier,
    # Calculate total economic damage
    total_economic_damage = prop_damage_usd + crop_damage_usd,
    # Calculate total health harm (Injuries + Fatalities)
    total_health_harm = FATALITIES + INJURIES
  ) %>%
  select(EVTYPE, total_health_harm, total_economic_damage) %>%
  filter(total_health_harm > 0 | total_economic_damage > 0)

