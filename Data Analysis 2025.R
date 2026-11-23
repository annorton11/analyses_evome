## Script to analyze data from 2025
## Created 9/30/2025
## Andie Norton
## Thsi script....
##
##
################################################################################################

# Load packages:
library(tidyverse)
library(lubridate)
library(hms)
library(googledrive)
library(googlesheets4)
library(janitor)
library(suncalc)
library(ggpmisc)
library(broom)
library(gt)
library(gridExtra)
library(tidytext)
library(colorspace)
library(ggfortify)
library(car) 

#setwd()




##   Wrangle Data       ########################################################################

#pull in the light Data
Light_DF <- read.csv("Light_qaqc_review.csv") 
  # fix time column
  Light_DF$date_time <- as.POSIXct(Light_DF$date_time, format="%Y-%m-%dT%H:%M:%OSZ", tz="UTC")
  # factor and organize site ID from N to S
  Light_DF$site_ID <- factor(Light_DF$site_ID, levels = c("SAGW", "CHRI", "MILK", "HAPP", "DANC", 
             "RUDY", "UOKS", "TOOL", "HERS", "GALB", "NUGG", "CLAR", "GRAY", "DOUG"))
  # factor and organize Logger ID
  Light_DF$Type <- factor(Light_DF$Type, levels = c("LIGHTO", "LIGHTU", "LIGHTL"))

# calcs to average L and U loggers for one "Overstream" avg
light_avg <- Light_DF %>% select(site_ID, date_time, Type, light_lux) %>% filter(Type == "LIGHTU" | Type == "LIGHTL") %>% 
  pivot_wider(names_from = Type, values_from = light_lux) %>% mutate(
    RiverAvg = (LIGHTL + LIGHTU) / 2) %>% 
      select(site_ID, date_time, RiverAvg)

# seperate out Open light logger for recombination with avergated over-stream logger
light_O <- Light_DF %>% select(site_ID, date_time, Type, light_lux) %>% filter(Type == "LIGHTO") 

# combine the two
light_comp <- left_join(light_O, light_avg, by = c("site_ID", "date_time"))

# pivot longer for analyses
df_long <- light_comp %>%
  rename(Type_original = Type) %>%pivot_longer(
    c(light_lux, RiverAvg),
    names_to = "Type",
    values_to = "value",
    names_transform = list(
      Type = ~ ifelse(.x == "light_lux", "LIGHTO", "RiverAvg")  ) )
  
#read in Lat/Long Data
  spreadsheetID <- "1SMBC-bQRoNC6SS4hRalTjo8DeXl7JAlpG7w_0x0x7DI"
LatLongDF <- as.data.frame(read_sheet(spreadsheetID, sheet = 2))

#read in densiom readings
  denssheetID <- "1AVDwEZrcHACwkKoc4QRDndfUWPsakXFYyjyHrWd1TO8"
DensiomDF <- as.data.frame(read_sheet(denssheetID, sheet = 1)) %>% select(site, ID, calc)

# add densiometer readings to data
densiom_data <- left_join(Light_DF, DensiomDF, by = c("site_ID" = "site", "Type" = "ID")) %>% 
  mutate(calc = as.numeric(calc)) # ensure calc is numeric
  #unlist calc
  densiom_data$calc <- unlist(densiom_data$calc) 

# group and summarise light data by site and Type to compare to canopy cover readings
densiomplot_data <- densiom_data %>% group_by(site_ID, Type, calc) %>% 
  summarise(ulight = mean(light_lux, na.rm = TRUE))
  #ensure factors are ordered nicely for aesthetics
  densiomplot_data$Type <- factor(densiomplot_data$Type, levels = c("LIGHTO", "LIGHTU", "LIGHTL"))

# add in Lat Long
wLatLong <- left_join(densiomplot_data, LatLongDF, by = c("site_ID" = "Site_ID"))

# Read in Water Temperature
  file1 <- drive_get(as_id("1XYS_-tuSFLL3fJXWyqhjQBvDdFdwHUwe")) 
  # Download file to temp location
  tmp1 <- tempfile(fileext = ".csv")
  drive_download(file1, path = tmp1, overwrite = TRUE)
  # Read CSV
watertemp_DF <-  tmp1 %>%
  read_csv() %>%
  mutate(
    date_time = ymd_hms(
      sub(" AKDT$", "", date_time),
      tz = "America/Anchorage"   ) )


# read in nutrients, Needs DOC/TN values!
  ID2 <-  "1izkn-8GAcGdxYs80yPCqeZB5-WejlravT4IsZdiiNw4"
DIN_DF <- as.data.frame(read_sheet(ID2, sheet = 1, na = "NA")) %>%
  left_join(LatLongDF, by = c("site_ID" = "Site_ID"))

# pivot longer
DIN_DF_long <- pivot_longer(DIN_DF, cols = NO_ugL:TN_ugL, names_to = "Nutrient", values_to = "conc")
DIN_DF_long$Region <- factor(DIN_DF_long$Region, levels = c("NOBRO", "CEBRO", "SOBRO")) # order regions


# read in DO
  file <- drive_get(as_id("13txzKO7xOvH9072dktqo6OcVXr0xl-NZ")) 
  # Download file to temp location
  tmp <- tempfile(fileext = ".csv")
  drive_download(file, path = tmp, overwrite = TRUE)
  # Read CSV
DO_DF <-   tmp %>%
  read_csv() %>%
  mutate(
    date_time = ymd_hms(
      sub(" AKDT$", "", date_time),
      tz = "America/Anchorage"  ))
  
  
Templight <- watertemp_DF %>% group_by(site_ID) %>% summarise(utemp = mean(temperature_c, na.rm = TRUE))  

lighttemp <- light_avg %>% group_by(site_ID) %>% summarise(ulightRiver = mean(RiverAvg, na.rm = TRUE))

TempLight <- left_join(lighttemp, Templight, by = "site_ID")

densiom <- DensiomDF %>%  mutate(calc = as.numeric(calc)) %>% filter(ID != "LIGHTO") %>%
  group_by(site) %>% summarise(udens = mean(calc, na.rm = TRUE))

templightdens <- left_join(TempLight, densiom, by = c("site_ID" = "site"))
templightdens$udens[is.nan(templightdens$udens)] <- NA

all.temp.light1 <- left_join(light_avg, watertemp_DF, by = c("site_ID", "date_time"))


# for each row, calculate the datetime exactly 2 days later
all.temp.light <- all.temp.light1 %>%
  group_by(site_ID) %>%                    # Do this per site
  mutate(
    target_time = date_time + days(1)   )    # Add 2 days to each timestamp
# Join with the original data to find the temperature at target_time, new column temp_lag_2d
all.temp.light <- all.temp.light %>%
  left_join(
    all.temp.light1 %>% 
      select(site_ID, date_time, temperature_c),  # Columns to match
    by = c("site_ID" = "site_ID", "target_time" = "date_time")
  ) %>%
  rename(temp_lag_2d = temperature_c.y)   # Rename the joined temperature column
  # Ungroup to remove groupings (good practice)
  all.temp.light <- all.temp.light %>% ungroup()

# Remove rows where we couldn’t find a matching temperature 2 days later
all.temp.light_lagged <- all.temp.light %>%filter(!is.na(temp_lag_2d))

#  combine Light and DO, need to align times, DO data has 02 seconds in readings
LIGHT_DO <- light_avg %>%
  mutate(date_time = floor_date(date_time, unit = "minute")) %>% # round DO down to nearest minute
  left_join(DO_DF %>%
  mutate(date_time = floor_date(date_time, unit = "minute")),by = c("site_ID", "date_time")) %>%
  left_join(LatLongDF, by = c("site_ID" = "Site_ID")) %>% filter(DO_mgL > 4.5) # add coords

#average per day
LIGHT_DO_daily <- LIGHT_DO %>%
  mutate(Date = as.Date(date_time)) %>%
  group_by(site_ID, Date) %>%
  summarise(
    DO_daily = mean(DO_mgL, na.rm = TRUE),
    Light_daily = mean(RiverAvg, na.rm = TRUE),
    .groups = "drop"
  )

LIGHT_DO$Region <- factor(LIGHT_DO$Region, levels = c("NOBRO", "CEBRO", "SOBRO")) # order regions




###############################################################################################
###################   Data analysis   #########################################################

###################       LIGHT       ######################################

# Plot the raw data, SMOOTHED
ggplot(Light_DF, aes(x = date_time, y = light_lux, color = Type)) +
  geom_smooth( size = .75) +
  facet_wrap(~ site_ID, scales = "free_y", nrow=3) +
  labs(title = "GAM-smoothed light (lux) over time, north to south",
       x = NULL,
       y = "Light (Lux)") +
  theme_classic() + 
  scale_color_manual(
    values = c(
      "LIGHTO"   = "dodgerblue",
      "LIGHTU" = "limegreen", 
      "LIGHTL" = "darkgreen"),
    labels = c(
      "LIGHTO"   = "Open Canopy Logger",
      "LIGHTU" = "Upper Over-Stream Logger", 
      "LIGHTL" = "Lower Over-Stream Logger" ) )+ theme(
        strip.background = element_blank(),
        axis.text.x = element_text(size = 11), 
        axis.text.y = element_text(size = 10),
        axis.title = element_text(size = 14))

Light_DF$site_ID <- factor(DIN_DF_long$site_ID, levels = c("SAGW", "CHRI", "MILK", "HAPP", "DANC", 
                               "RUDY", "UOKS", "TOOL", "HERS", "GALB", "NUGG", "CLAR", "GRAY", "DOUG"))
    
### box plots
ggplot(Light_DF, aes(x =  site_ID, y = light_lux, fill = Type)) +
  geom_boxplot() +  scale_fill_manual(values = c(
    "LIGHTO"   = "dodgerblue",
    "LIGHTU" = "limegreen", 
    "LIGHTL" = "darkgreen"),
labels = c(
  "LIGHTO"   = "Open Canopy Logger",
  "LIGHTU" = "Upper Over-Stream Logger", 
  "LIGHTL" = "Lower Over-Stream Logger" )) +
  labs(
    title = NULL,
    x = "Site",
    y = "Dissolved Oxygen (mg/L)") +
  theme_classic() +theme(
    axis.text.x = element_text(angle = 45, hjust = 1))  # rotate labels 45 degrees


# plot avgd stream Light data vs open
ggplot(df_long, aes(x = date_time, y = value, color = Type)) +
  geom_smooth( size = .75) +
  facet_wrap(~ site_ID, scales = "free_y") +
  labs(title = "GAM-smoothed light (lux) over time, north to south",
       x = "Date",
       y = "Light (Lux)") +
  theme_minimal() +  scale_color_manual(
    values = c(
      "LIGHTO"   = "dodgerblue",
      "RiverAvg" = "forestgreen"
    ),
    labels = c(
      "LIGHTO"   = "Open Canopy Logger",
      "RiverAvg" = "Avg Over-Stream" )  )

#box plot of light    
ggplot(df_long, aes(x = site_ID, y = value, fill = Type)) +
  geom_boxplot() +
  labs(title = "Light (Lux) over time",
       x = "Site",
       y = "Light (Lux)") +
  theme_minimal() +  scale_fill_manual(
    values = c(
      "LIGHTO"   = "skyblue",
      "RiverAvg" = "lightgreen"
    ),
    labels = c(
      "LIGHTO"   = "Open Canopy Logger",
      "RiverAvg" = "Avg Over-Stream"   )  )





################      CANOPY COVER      #####################################

# plot canopy cover over light logger vs avg logger reading
ggplot(densiomplot_data, aes(calc, ulight, color = Type)) +
  geom_point(size = 1.5, shape = 19) +
  geom_smooth(method = "lm", se = FALSE, linewidth = 0.5) +
  labs(title = "Canopy cover over logger vs mean logger reading",
       x = "Canopy Cover (%)",
       y = "Mean Light (Lux)") + theme_classic()  + 
  scale_color_manual(values = c(
    "LIGHTO"   = "dodgerblue",
    "LIGHTU" = "limegreen", 
    "LIGHTL" = "darkgreen"),
    labels = c(
      "LIGHTO"   = "Open Canopy Logger",
      "LIGHTU" = "Upper Over-Stream Logger", 
      "LIGHTL" = "Lower Over-Stream Logger") ) 

# get stats for trendlines into a table
  coef <- densiomplot_data %>%
     group_by(Type) %>%
     do(tidy(lm(ulight ~ calc, data = .))) %>%
     filter(term == "calc")
  r2 <- densiomplot_data %>%
     group_by(Type) %>%
     do(glance(lm(ulight ~ calc, data = .))) %>%
     select(Type, r.squared)
  # combine stats into one DF
    coef_table <- left_join(coef, r2, by = "Type")
  # adjust names and values of stats for fitting into a neat table
    coef_table_pretty <- coef_table %>%
       mutate(
           term = ifelse(term == "calc", "canopy cover", term),
           Type = recode(
          Type,
        "LIGHTO" = "Open Canopy Logger",
        "LIGHTU" = "Upper Over-Stream Logger",
        "LIGHTL" = "Lower Over-Stream Logger" )  ) %>%
       mutate(
           estimate  = round(estimate, 1),
         std.error = round(std.error, 1),
         statistic = round(statistic, 3),
          p.value   = signif(p.value, 3),
          r.squared = round(r.squared, 3)  )
  # put parameters into a table and adjust aesthetics
    table_plot <- tableGrob(
       coef_table_pretty,
       rows = NULL,
        theme = ttheme_default(
       core = list(
           fg_params = list(cex = 0.9),             # font size
           bg_params = list(fill = "white", col = "black") # black grid, no fill
       ),
    colhead = list(
      fg_params = list(cex = 1, fontface = "bold"),  # bold headers
      bg_params = list(fill = "grey90", col = "black") )))
  # save the table
  ggsave("trendline_stats.png", table_plot,
    width = 10,
    height = 3,
    dpi = 300)


# plot latidue and canopy cover
  wLatLong %>% filter(Type != "LIGHTO") %>% print() %>%
  ggplot(aes(Lat, calc)) +
    geom_point(size = 1.5, shape = 19) +
    geom_smooth(method = "lm", se = FALSE, linewidth = 0.5) +
    labs(title = "Latitude vs Canopy Cover",
         x = "Latitude",
         y = "Cover (%)") + theme_classic() + theme(
    axis.text.x = element_text(size = 11), 
    axis.text.y = element_text(size = 11),
    axis.title = element_text(size = 14), 
    plot.title = element_text(size = 14, face = "bold"))

  
  
  
  
####### LIGHT AND H2O TEMP  ################################################

### simple dot plot comparing the two side by side with trend line - there is a highly signif trend 
ggplot(all.temp.light1, aes(RiverAvg, temperature_c)) +
    geom_point(size = 1.5, shape = 19) +
    geom_smooth(method = "lm", se = FALSE, linewidth = 0.5) +
    labs(title = "Mean Light vs Mean Temp",
         x = "Mean Light Reading",
         y = "Mean Temperature") + theme_classic() 
  summary(lm(RiverAvg ~ temperature_c, all.temp.light))
  
  scale_factor <- sd(all.temp.light$RiverAvg, na.rm = TRUE) /
    sd(all.temp.light$temperature_c, na.rm = TRUE)
  
  
  ## compare avg temp with avg densiom, even if filtering out S sites the relationship is poo
 templightdens %>% filter(!site_ID %in% c("DOUG", "NUGG", "CLAR", "GRAY")) %>% ggplot(aes(udens, utemp)) +
    geom_point(size = 1.5, shape = 19) +
    geom_smooth(method = "lm", se = FALSE, linewidth = 0.5) +
    labs(title = "Mean Light vs Mean Temp",
         x = "Mean Canopy Cover",
         y = "Mean Temperature") + theme_classic() 
  summary(lm(RiverAvg ~ temperature_c, all.temp.light))
  
  scale_factor <- sd(all.temp.light$RiverAvg, na.rm = TRUE) /
    sd(all.temp.light$temperature_c, na.rm = TRUE)
  
  
### same-axis plot for each site to see correlating between two, help determine lag
  site_list <- unique(all.temp.light$site_ID)
  
  for (s in site_list) {
    site_data <- all.temp.light %>% filter(site_ID == s)
    p <- ggplot(site_data, aes(x = date_time)) +
      stat_smooth(aes(y = RiverAvg, color = "Light"), method = "loess", se = FALSE,
        span = 0.2, linewidth = 0.8) + 
      stat_smooth(aes(y = temperature_c * scale_factor, color = "Temperature"), method = "loess",
        se = FALSE, span = 0.2, linewidth = 0.8) + 
      scale_y_continuous(name = "Light (LOESS-smoothed)", sec.axis = sec_axis(~ . / scale_factor,
                name = "Water Temperature (LOESS-smoothed)")) + 
      scale_color_manual(values = c("Light" = "goldenrod3", "Temperature" = "steelblue")) +
      labs(title = paste("LOESS-Smoothed Light and Water Temperature – Site", s), x = "Date", color = NULL) +
      scale_x_datetime(date_breaks = "15 days", date_minor_breaks = "1 day", date_labels = "%m-%d"
      ) + theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
       theme_light()
    print(p)
  }
  

# Plot Light vs 2-day-lagged Temperature
  ggplot(all.temp.light_lagged, aes(x = RiverAvg, y = temp_lag_2d)) +
    geom_point(size = 1.5, shape = 19, alpha = 0.6) +  # Scatter plot
    geom_smooth(method = "lm", se = FALSE, linewidth = 0.6) +  # Linear trend
    labs(
      title = "Mean Light vs Water Temperature (2-Day Lag)",
      x = "Mean Light Reading (Day t)",
      y = "Mean Water Temperature (Day t + 2)"
    ) +
    theme_classic()
  
  summary(lm(temp_lag_2d ~ RiverAvg, data = all.temp.light_lagged))
        # not very strong trend but a signif trend all the same
  
  
  
  
##########  LIGHT AND DO  ###############################################
  
  # individual site Plots of time vs DO
  site_list <- unique(LIGHT_DO$site_ID)
  
  for (s in site_list) {
    site_data <- LIGHT_DO %>% filter(site_ID == s)
 p <- ggplot(site_data, aes(x = date_time, y = DO_mgL)) +
   geom_point(color = "grey60", alpha = 0.4, size=1) +
    geom_smooth(span=0.2) +
    labs(
      title = paste("_",s), 
      x = "Date-Time",
      y = "Dissolved Oxygen (mg/L)"
    ) +
    theme_classic()
 print(p)
  }

  
# facet wrapped instead of individual  
  ggplot(LIGHT_DO, aes(x = date_time, y = DO_mgL)) +
    geom_point(color = "grey60", alpha = 0.4, size=1) +
    geom_smooth(span=0.2) + facet_wrap(vars(site_ID), scales = "free") +
    labs(
      title = NULL, 
      x = NULL,
      y = "Dissolved Oxygen (mg/L")+
      theme_classic() + theme(
    strip.background = element_blank(),  
      axis.title.y = element_text(size = 14)) +
    scale_x_datetime(date_breaks = "1 month", date_labels = "%b")
  
  
  #time vs DO for all together
  ggplot(LIGHT_DO, aes(x = date_time, y = DO_mgL, color = site_ID, linetype = Region)) +
    geom_smooth(span = 0.2) + 
    labs(
      title = NULL,
      x = "Date",
      y = "Dissolved Oxygen (mg/L") +
    theme_classic()
  
  
  # individual site Plots of Light vs DO
  site_list <- unique(LIGHT_DO_daily$site_ID)
  
  for (s in site_list) {
    site_data <- LIGHT_DO_daily %>% filter(site_ID == s)
    p <- ggplot(site_data, aes(x = Light_daily, y = DO_daily)) +
      geom_point(size = 1.5, shape = 19, alpha = 0.6) +  # Scatter plot
      geom_smooth(method = "lm", se = FALSE, linewidth = 0.6) + 
      labs(
        title = paste("_",s), 
        x = "Stream-Averaged Light Reading (Lux)",
        y = "Dissolved Oxygen (mg/L"
      ) +
      theme_classic()
    print(p)
  }  

  
### box plots
  LIGHT_DO$site_ID <- factor(LIGHT_DO$site_ID, levels = c("DOUG", "GRAY", "CLAR", "NUGG", "CHAN", "GALB", 
                        "HERS", "TOOL", "UOKS", "RUDY", "DANC", "HAPP", "MILK", "CHRI", "SAGW"))
  ggplot(LIGHT_DO, aes(x =  site_ID, y = DO_mgL, fill = Region)) +
    geom_boxplot() +  scale_fill_manual(values = c("NOBRO" = "#619CFF", "CEBRO" = "pink", "SOBRO" = "#F8766D")) +
    labs(
      title = NULL,
      x = "Site",
      y = "Dissolved Oxygen (mg/L)") +
    theme_classic() +theme(
      axis.text.x = element_text(angle = 45, hjust = 1))  # rotate labels 45 degrees
  
  
  
  
  
########################  DISSOLVED NUTRIENTS ###########################################
  
# plot each nutrient across sites as box plots with facet wrapping
  # make list of unique Nuts for looping 
  nut_list <- unique(DIN_DF_long$Nutrient)
  # set fill colors
  fill_colors <- c(NOBRO = "#619CFF", CEBRO = "lightgreen", SOBRO = "#F8766D")
  # set outline colors
  outline_colors <- sapply(fill_colors, function(x) grDevices::adjustcolor(x, red.f = 0.6, green.f = 0.6, blue.f = 0.5))
  #lookup table for nutrient labels
  nut_labels <- c(
    "TN_ugL" = "Total Dissolved Nitrogen",
    "DOC_ugL" = "Dissolved Organic Carbon", 
    "NH4_ugL" = "Ammonium",
    "NO_ugL" = "Nitrate",
    "PO4_ugL" = "Phosphate")
   
  DIN_DF_long$site_ID <- factor(DIN_DF_long$site_ID, levels = c("SAGW", "CHRI", "MILK", "HAPP", "DANC", 
                              "RUDY", "UOKS", "TOOL", "HERS", "GALB", "CHAN", "NUGG", "CLAR", "GRAY", "DOUG"))

 # plot boxplots  across sites of each nutrient
for (s in nut_list) {
    nut_data <- DIN_DF_long %>% filter(!(Nutrient == "NH4_ugL" & conc > 1000)) %>% filter(Nutrient == s)
  p <- ggplot(nut_data, aes(site_ID, conc, fill = Region)) + 
    scale_fill_manual(values = fill_colors) +
    geom_boxplot(aes(color = Region)) + 
    scale_color_manual(values = outline_colors) +
    labs(title = NULL,
         x = NULL,
         y = paste(nut_labels[s], " (µg/L)")) + theme_classic() + 
    theme(axis.text.x = element_text(size = 11, angle = 45, hjust = 1), 
          axis.text.y = element_text(size = 11),
          axis.title = element_text(size = 14)) 
  print(p)
  }


## Nutrient Heat Map 
  # define test list
  nuts <- c("TN_ugL", "DOC_ugL","NH4_ugL", "NO_ugL", "PO4_ugL")
  constituents <- c("DO", "TN_ugL", "DOC_ugL","NH4_ugL", "NO_ugL", "PO4_ugL")
  
  # Safely handle list columns, converting them to characters if necessary,
  DINhm_DF <- DIN_DF %>% 
    mutate(across(where(is.list), ~ map_chr(., ~ ifelse(length(.) == 0 || is.null(.), "", as.character(.))))) 
  
  # get mean DO values
  DO_vals <- LIGHT_DO %>% group_by(site_ID) %>%
    summarise(DO = mean(DO_mgL, na.rm = TRUE)) 
  
  # Summarise for mean values
  DINhm_DF <- DINhm_DF %>%
    group_by(site_ID) %>%
    summarise(across(all_of(nuts), \(x) mean(x, na.rm = TRUE)), .groups = "drop") %>%
    left_join(DO_vals, by = "site_ID")
  
  # Reshape for heatmap (long format)
  DINhm_long <- DINhm_DF %>%
    select(site_ID, all_of(constituents)) %>%
    pivot_longer(
      cols = all_of(constituents),
      names_to = "Constituent",
      values_to = "Value"
    )
  
  # Normalize per constituent
  DINhm_long <- DINhm_long %>%
    group_by(Constituent) %>%
    mutate(Value_scaled = scales::rescale(Value)) %>%  # scales 0-1 per constituent
    ungroup()
  
  # Sort Sites from N to S
  site_order <- c("DOUG", "GRAY", "CLAR", "NUGG", "CHAN", "GALB", "HERS", "TOOL", "UOKS", "RUDY", "DANC", "HAPP", 
          "MILK", "CHRI", "SAGW")
  DINhm_long$site_ID <- factor(DINhm_long$site_ID, levels = site_order)
  
  # Order constituents
  constituent_order <- c("DO", "DOC_ugL", "PO4_ugL", "TN_ugL", "NO_ugL", "NH4_ugL")
  DINhm_long$Constituent <- factor(DINhm_long$Constituent, levels = constituent_order)
  nut_labels <- c(
    "TN_ugL" = "Total N",
    "DOC_ugL" = "Organic Carbon", 
    "NH4_ugL" = "Ammonium",
    "NO_ugL" = "Nitrate",
    "PO4_ugL" = "Ortho-Phosphate",
    "DO" = "Oxygen")
  
  # Plot heatmap with scaled colors
  ggplot(DINhm_long, aes(x = Constituent, y = site_ID, fill = Value_scaled)) +
    geom_tile(color = "white") +
    scale_fill_gradient(low = "#c1f7f4", high = "black",  na.value = "white",
            breaks = c(0, 1), labels = c("Min value", "Max value")) +
    theme_minimal() + 
    scale_x_discrete(labels = nut_labels) +
    theme(
      axis.text.x = element_text(size = 10, angle = 30, hjust = 0.85),
      axis.text.y = element_text(size = 11), 
      axis.title = element_blank(), 
      title = element_text(size=11) ) + 
    labs(fill = "Mean Concentration") +
    
    ggtitle("Relative Mean Dissolved Nutrient Levels")
  
  
  
  
  
########################    CHLOROPHYLL   ###########################################
  
 chlDF <- read.csv("mean_chl.csv")
  chlDFs <- left_join(PCA_DF, chlDF, by = c("site_ID" = "Site_ID"))  %>%
    select(-c(X)) %>%
    filter(site_ID != "CHAN" & site_ID != "RUDY")
  
ggplot(chlDFs, aes(Lat, u_unc_chl)) + geom_point() + theme_classic()+
  geom_smooth(method = "lm", se = FALSE, linewidth = 0.5)




########## PCA analysis ##################################
  
  # prep database
  DIN_mean <- DIN_DF %>% group_by(site_ID) %>% summarise(across(c(NO_ugL, PO4_ugL, NH4_ugL, DOC_ugL, TN_ugL), \(x) mean(x, na.rm = TRUE)))
  DO_mean <- DO_DF %>% group_by(site_ID) %>% summarise(uDO = mean(DO_mgL, na.rm = TRUE))
  PCA_DF <- DIN_mean %>% left_join(templightdens, by = "site_ID") %>% left_join(DO_mean, by = "site_ID") %>%
    left_join(LatLongDF, by = c("site_ID" = "Site_ID"))

 Clustering_DF <- PCA_DF  
    
filename <- "data_for_clustering-norton.csv" # Create the filename with the date appended
  write_csv(Clustering_DF, filename) # export
  
  
  # remove NAs - CHAN and RUDY (no densiom data)
  PCA_DF <- PCA_DF %>%
    filter(site_ID != "CHAN" & site_ID != "RUDY") %>%
    select(-c(Long, River_Name))
  
  # Separate numeric data from Site column
  numeric_data <- PCA_DF %>% select(where(is.numeric))
  sites <- PCA_DF$site_ID  # save site names for labeling
  region <- PCA_DF$Region
  
  # Standardize numeric variables
  data_scaled <- scale(numeric_data)
  
  # Run PCA
  pca <- prcomp(data_scaled, center = TRUE, scale. = TRUE)
  
  # Summary of PCA
  summary(pca)
  
  # Variable loadings
  loadings <- pca$rotation
  print(loadings)
  
  # PCA plot of sites
  pca_scores <- as.data.frame(pca$x)
  pca_scores$site_ID <- sites
  pca_scores$region <- region
  
  
  # Get loadings scaled for plotting arrows
  loadings_scaled <- as.data.frame(pca$rotation) * 2  # adjust factor for arrow length
  
  ggplot(pca_scores, aes(x = PC1, y = PC2)) +
    geom_point(size = 2, aes(color = region)) +
    geom_text(aes(label = site_ID), vjust = -0.5, hjust = 0.1, size = 3) +
    geom_segment(data = loadings_scaled,
                 aes(x = 0, y = 0, xend = PC1, yend = PC2),
                 arrow = arrow(length = unit(0.3, "cm")), color = "red") +
    geom_text(data = loadings_scaled,
              aes(x = PC1 * 1.1, y = PC2 * 1.1, label = rownames(loadings_scaled)),
              color = "red", size = 3, vjust =0.5, hjust = 0.9) +
    xlab(paste0("PC1 (", round(summary(pca)$importance[2,1]*100,1), "%)")) +
    ylab(paste0("PC2 (", round(summary(pca)$importance[2,2]*100,1), "%)")) +
    ggtitle("PCA Biplot of Sites and Variables") +
    theme_classic()
  
  
  
  
  ########################    LDA Analysis   ###########################################
  
  
  # Load necessary library
  library(MASS)  
  
  # Ensure Region is a factor
  chlDFs$Region <- as.factor(chlDFs$Region)
  
  # Fit LDA model
  lda_model <- lda(Region ~ NO_ugL + PO4_ugL + NH4_ugL + ulightRiver + utemp  + uDO, data = chlDFs)
  
  # View model summary
  lda_model
  
  # Predict on the same data
  lda_pred <- predict(lda_model)
  
  # Predicted classes
  lda_pred$class
  
  # Posterior probabilities for each class
  lda_pred$posterior
  
  # Confusion Matrix
  table(Predicted = lda_pred$class, Actual = chlDFs$Region)
  
  # Plot LDA results (first 2 discriminant functions)
  library(ggplot2)
  library(ggrepel)
  
  lda_values <- data.frame(LD1 = lda_pred$x[,1],
                           LD2 = lda_pred$x[,2],
                           Region = chlDFs$Region, 
                           site_ID = chlDFs$site_ID)
  
  ggplot(lda_values, aes(x = LD1, y = LD2, color = Region)) +
    geom_point(size = 3) +
    labs(title = "LDA: Chlorophyll Data by Region",
         x = "LD1", y = "LD2") +
    theme_minimal() +
    geom_text_repel(
      aes(label = site_ID),
      size = 3,
      box.padding = 0.3,
      point.padding = 0.2,
      segment.size = 0.2,
      max.overlaps = Inf
    ) +
    stat_ellipse(level = 0.95) + # optional: show 95% confidence ellipse
    theme_classic(base_size = 14) +
    labs(
      x = paste0("LD1 (", round(100 * lda_model$svd[1]^2 / sum(lda_model$svd^2), 1), "%)"),
      y = paste0("LD2 (", round(100 * lda_model$svd[2]^2 / sum(lda_model$svd^2), 1), "%)"),
      title = "Linear Discriminant Analysis: Region Separation"
    )
  
  