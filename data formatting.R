library(tidyverse)
library(lubridate)
library(hms)
library(janitor)
library(broom)

resins2025 <- read.csv("data/CN_NEW 2025 Resin extracts.csv") 

resins2025_long <- resins2025 %>%
  pivot_longer(
    cols = c(NO3.N_mgL, NH4.N_mgL, PO4.P_mgL,
             NO3.N_ug_cm2_d, NH4.N_ug_cm2_d, PO4.P_ug_cm2_d),
    names_to = c("ion", ".value"),
    names_pattern = "(NO3.N|NH4.N|PO4.P)_(mgL|ug_cm2_d)"
  ) %>%
  rename(
    concentration_mgL = mgL,
    concentration_ug_cm2_d = ug_cm2_d
  )
  
names(resins2025_long) <- tolower(names(resins2025_long))

resins2025_long <- resins2025_long %>%
  filter(!is.na(concentration_mgl) & !is.na(concentration_ug_cm2_d ))

coords <- read.csv("data/Vegetation Plot IDs and coords.csv")
coords <- coords %>% filter(first_year != "2026")

resins2025_long1 <- left_join(resins2025_long, coords, by = c("site", "plot")) 

write.csv(resins2025_long1, "resins.csv")



#read in Lat/Long Data
spreadsheetID <- "1SMBC-bQRoNC6SS4hRalTjo8DeXl7JAlpG7w_0x0x7DI"
LatLongDF <- as.data.frame(read_sheet(spreadsheetID, sheet = 2))



# read in nutrients 2025
ID2 <-  "1izkn-8GAcGdxYs80yPCqeZB5-WejlravT4IsZdiiNw4"
DIN_DF <- as.data.frame(read_sheet(ID2, sheet = 1, na = "NA")) %>%
  left_join(LatLongDF, by = c("site_id" = "Site_ID"))

# pivot longer
DIN_DF_long <- pivot_longer(DIN_DF, cols = nox_ugl:tn_ugl, names_to = "Nutrient", values_to = "conc")
DIN_DF_long$Region <- factor(DIN_DF_long$Region, levels = c("NOBRO", "CEBRO", "SOBRO")) # order regions



# read in nutrients 2026
ID2 <-  "1TgJk7JzMcAHDuznEacVI79u3NkBBwXJJGCeMHoPOvus"
DIN_DF <- as.data.frame(read_sheet(ID2, sheet = 1, na = "NA")) %>%
  left_join(LatLongDF, by = c("site_id" = "Site_ID"))

# pivot longer
DIN_DF_long <- pivot_longer(DIN_DF, cols = nox_ugl:tn_ugl, 
                            names_to = "Nutrient", values_to = "conc")
DIN_DF_long$Region <- factor(DIN_DF_long$Region, 
                             levels = c("NOBRO", "CEBRO", "SOBRO")) # order regions

