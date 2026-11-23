# 
# Exploring EVOME temp sensor data
# Andie Norton 10.17.2025
# This script reads in the data from the EVOME drive that was processed and QA/QCd by the
# "EVOME_HOBO_MXtemp_CleanQAQC.R" script the purpose is to explore the data via varying statistical 
# tests, figures, and comparisons
#
#####################################################################################################

library(googlesheets4)
library(tidyverse)
library(lubridate)
library(hms)
library(googledrive)
library(dplyr)
library(readr)
library(purrr)
library(janitor)
library(lme4)


# read in the data file from the Evome Google drive, selecting the most recently modified version of
#  watertemp_CLEANED files if multiple exist
drive_auth()

folder_id <- "1digEBvrgLAxeUKROYWgJTunhAg9wBy6g"
files <- drive_ls(as_id(folder_id))
watertemp_files <- files %>%
  filter(grepl("^watertemp_CLEANED_", name))

if (nrow(watertemp_files) == 0) {
  stop("No files found that match pattern 'watertemp_CLEANED_'")
}

watertemp_files <- watertemp_files %>%
  mutate(modified_time = purrr::map_chr(drive_resource, "modifiedTime")) %>%
  mutate(modified_time = as.POSIXct(modified_time, format = "%Y-%m-%dT%H:%M:%S", tz = "UTC"))

# Get the latest file (most recently modified)
latest_file <- watertemp_files %>%
  arrange(desc(modified_time)) %>%
  slice(1)

# Download and read it
drive_download(latest_file, path = "watertemp_latest.csv", overwrite = TRUE)
tempDF <- read_csv("watertemp_latest.csv")


# add in Regions column
tempDF <- tempDF %>%
  mutate(
    Region = case_when(
      site_ID %in% c("SAGW", "SAGW2024", "CHRI", "MILK", "HAPP", "DANC") ~ "North",
      site_ID %in% c("GALB", "TOOL", "RUDY", "UOKS", "UOKSL", "HERS") ~ "Central",
      site_ID %in% c("GRAY", "DOUG", "CLAR", "CLAR2024", "NUGG") ~ "South",
      TRUE ~ NA_character_  
    )
  )


# add in Lat Longs
sheet_url <- "https://docs.google.com/spreadsheets/d/1SMBC-bQRoNC6SS4hRalTjo8DeXl7JAlpG7w_0x0x7DI/edit?gid=1059319875#gid=1059319875"
LatlongDF <- read_sheet(sheet_url, sheet = "Lat Long and region for R") %>%
select(-Region)
tempDF <- tempDF %>% merge( LatlongDF, by.x = "site_ID", by.y = "Site_ID" , all.x=TRUE) %>%
  mutate(
    Region = factor(Region, levels = c("South", "Central", "North"))
  )


###############################################################################################
########################    General Stat Summaries   ##########################################

tempDF$date_time <- as.POSIXct(tempDF$date_time, format = "%Y-%m-%d %H:%M")

# Summary stats by Region and Site
tempDF %>%
  group_by(Region, site_ID) %>%
  summarize(
    mean_temp = mean(temperature_c, na.rm = TRUE),
    sd_temp = sd(temperature_c, na.rm = TRUE),
    n = n()
  ) %>% ungroup() 

tempDF <- tempDF %>%
  filter(!site_ID %in% c("CLAR2024", "SAGW2024")) %>%   #remove this eventually!!!
   ungroup()

tempDF$site_ID <- as.factor(tempDF$site_ID)

tempDF %>%
  mutate(site_region = paste0(site_ID, " (", Region, ")"))  %>%

  # Plot temperature vs time
ggplot(aes(x = date_time, y = temperature_c, group = site_ID, color = site_ID)) +
  geom_smooth(method = "loess", se = TRUE, span = 0.4, linewidth = 1.5) +  # lines by site
  theme_classic() +
  labs(x = NULL, y = "Temperature (°C)", color = "Site") +
  scale_x_datetime(
    date_breaks = "2 weeks",      # space labels every "___"
    date_labels = "%d %b"         # format
  ) + theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 11),
    axis.text.y = element_text(size = 11), 
    axis.title.y = element_text(size = 12),
    legend.position = "right",
    legend.key.width = unit(2, "cm"),       # wider legend lines
    legend.key.height = unit(0.6, "cm"),    # taller keys
    legend.text = element_text(size = 10),  # readable text
    legend.title = element_text(size = 11, face = "bold") )  +
  scale_color_manual(
    values = c(
      "GALB" = "#DBE35F",
      "HERS" = "#b2df8a",
      "TOOL" = "#33a02c",
      "UOKS" = "#7cb342",
      "UOKSL"= "gray55",
      "RUDY" = "#004d00",
      "DANC" = "#a6cee3",
      "HAPP" = "#1f78b4",
      "MILK" = "#4a90e2",
      "CHRI" = "#005b96",
      "SAGW" = "navy",
      "NUGG" = "#fdbf6f",
      "CLAR" = "#ff7f00",
      "GRAY" = "#d73027",
      "DOUG" = "#990000"
    )
  )

# Plot temperature vs Latitude
ggplot(tempDF, aes(x = Lat, y = temperature_c)) +
  geom_point(aes(color = Region)) +
  geom_smooth(method = "lm", se = TRUE, color="black", linewidth = 1) +
  theme_minimal() +
  labs(x = "Latitude", y = "Temperature (°C)", color = "Region")

 # plot temps by site, ordered by temp_c means
ggplot(tempDF, aes(reorder(site_ID, temperature_c, FUN = mean), temperature_c)) + geom_boxplot(aes(fill=Region)) + theme_classic() +
  labs(x = "Site", y = "Temperature (°C)", color = "Region") + theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

# plot temps by site, ordered by latitude
tempDF %>% filter(!site_ID %in% c("UOKSL")) %>% 
  ggplot(aes(reorder(site_ID, Lat), temperature_c)) + geom_boxplot(aes(fill=Region), outlier.size = 1) + theme_classic() +
  labs(x = "Site", y = "Temperature (°C)") + theme(
    axis.text.x = element_text(angle = 45, hjust = 1) 
  )


#################################################################
#standardize temperatures across days
tempDF_z <- tempDF %>% mutate(day = as.Date(date_time))  %>%
  group_by(day) %>%
  mutate(temp_z = (temperature_c - mean(temperature_c, na.rm = TRUE)) / sd(temperature_c, na.rm = TRUE)) %>%
  ungroup()

# Plot temperature_z vs latitude
ggplot(tempDF_z, aes(x = Lat, y = temp_z)) +
  geom_jitter(aes(color = Region)) +
  geom_smooth(method = "lm", se = TRUE, color="black", size = 1) +
  theme_minimal() +
  labs(x = "Latitude", y = "Degree Days")

# plot temp_z by site
ggplot(tempDF_z, aes(reorder(site_ID, temp_z, FUN = mean), temp_z)) + geom_boxplot(aes(fill=Region), outlier.size = 1.5) + 
  theme_classic() +labs(x = "Site", y = "Degree Days") + theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

# plot temps by site, ordered by latitude
tempDF_z %>% filter(!site_ID %in% c("UOKSL")) %>% 
  ggplot(aes(reorder(site_ID, Lat), temp_z)) + geom_boxplot(aes(fill=Region), outlier.size = 1) + theme_classic() +
  labs(x = "Site", y = "Degree Days") + theme(
    axis.text.x = element_text(angle = 45, hjust = 1) 
  )

##############################################################################################
###################################      Models      #########################################

# linear model
model_Lat <- lm(temp_z ~ Lat, data = tempDF_z)
summary(model_Lat)

# Mixed Model random effect
model_gradient <- lmer(
  temp_z ~ scale(day, scale = FALSE) + scale(Lat, scale = FALSE) + (1 | site_ID),
  data = tempDF_z
)
summary(model_gradient)

