library(dplyr)
library(tidyverse)
library(readxl)
library(readr)
library(tidyr)

Cov1 <- read_csv("VT_percent_cover_README.csv")

# run thru with 6 obs #
# test1 <- head(Cov1)

####### Break file Names into Columns ######

Cov2 <- Cov1 %>%
  # date, site code, transect, meter marking
  extract(
    Name,
    into = c("Date", 
             "SiteCode_STARS", 
             "Transect", 
             "MeterMarking"),
    regex = "(?i).*?(\\d{4}-\\d{2}-\\d{2})_([^_]+)_([^_]+)_([^_]+?)(?:_(?:top|bot))?\\.(?:JPG|jpeg|png)$",
    remove = FALSE) %>%
  # turn "Name" into "Photo"
  rename(Photo = Name)%>%
  # separate date into components #
  separate(
    Date,
    into = c("Year", "Month", "Day"), 
    sep = "-",
    remove = FALSE) %>%
  select(-Path, -`Relative Path`) %>% # remove path & relative path cols
  mutate(
    Year = as.numeric(Year),
    Month = as.numeric(Month),
    Day = as.numeric(Day),
    MeterMarking = as.numeric(MeterMarking),
    Date = as.Date(Date))%>%
  unite(SiteCode_STARS, #??????
        Transect, 
        sep = "_", 
        col = "TransectID", 
        remove = F) %>%
  mutate(
    QuadID = paste(TransectID, 
                   sprintf("%05.2f", 
                           MeterMarking), 
                   sep = "_")
  )

######## import site & shore lvl data ############

# site data
read_excel("~/Cal Poly/Gravem Lab - Documents/Projects/Intertidal Monitoring/SitesAndMaps/SiteList_STARS_2026-10-13_NHH.xlsx") %>%
  select(Cape, Region, SiteCode_STARS, Site, Latitude, Longitude, SiteType) -> Sites


# shore level data
read_excel("~/Cal Poly/Gravem Lab - Documents/Projects/Intertidal Monitoring/ShoreLevels/Data_ShoreLevels/Projects_All/VertTrans_ShoreLevels/ShoreLevels_VertTrans_2026-10-09_NHH.xlsx") %>%
  rename(SiteCode = SiteCode_STARS) %>%
  select(QuadID, ShoreLevelOfPoint_mMLLW) -> ShoreLevels1

Cov3 <- Cov2 %>%
  left_join(Sites,(by =
                     "SiteCode_STARS")) %>%
  left_join(ShoreLevels1,(by =
                            "QuadID"))


####### Add Pre Wasting Bed Limit Data and Classify Bed Zones #######

read_excel("~/Cal Poly/Gravem Lab - Documents/Projects/Intertidal Monitoring/VerticalTransects/Data_VerticalTransects/Data_VT_BedLimits/BedLimits_Master/PreWastingBedLimits_2026-12-01_NHH.xlsx") %>%
  select(TransectID, LL_Main_mMLLW,ML_Main_mMLLW,UL_Main_mMLLW) -> PreWastingBedLimits1

Cov6 <- Cov3 %>% # Original code used the dataset from Cov1, which doesn't have a column called 'TransectID'. It was created in Cov2. We changed it to be Cov6 <- Cov4
  left_join(PreWastingBedLimits1, by = "TransectID")%>%
  mutate(
    OriginalBedPosition = case_when(
      ShoreLevelOfPoint_mMLLW > UL_Main_mMLLW ~ "Above Bed",
      ShoreLevelOfPoint_mMLLW > ML_Main_mMLLW &
        ShoreLevelOfPoint_mMLLW <= UL_Main_mMLLW ~ "Upper Bed",
      ShoreLevelOfPoint_mMLLW >= LL_Main_mMLLW &
        ShoreLevelOfPoint_mMLLW <= ML_Main_mMLLW ~ "Lower Bed",
      ShoreLevelOfPoint_mMLLW < LL_Main_mMLLW ~ "Below Bed",
      TRUE ~ NA_character_)) # Looking at the data, the code is doing what it's supposed to with the limits, but I'm not sure if the limits need to be changed or if they're backwards or something. I found a few weird points where the mussels would be labeled as 'Above Bed', but it was still following the guidelines. The only thing we changed was using Cov4 instead of Cov1 and renaming the new datasheet to Cov6. 

##### Arrange columns #####

col_order <- c()

Cov7 <- Cov6 %>%
  select(QuadID, `TransectID`,
         Date,Year,Month,Day,
         Cape, Region, SiteCode_STARS, Site, Latitude, Longitude, SiteType,
         Transect,MeterMarking,ShoreLevelOfPoint_mMLLW, Photo,
         `Total Patches`, everything()) # rearrange

# save file as new master in master data file and in current stats folder

# write_csv(Cov7, paste0("VT_PercentCover_", Sys.Date(), ".csv"))

Cov7$ID <- seq(1, nrow(Cov7))

Cov7 %>%
  select(-Label, -`Patch Count`) %>%
  distinct() -> location_data

Cov7 %>%
  select(ID, Label, `Patch Count`) %>%
  complete(
    ID,
    Label,
    fill = list(`Patch Count` = 0)) %>%
  left_join(location_data, by = "ID") %>%
  select(QuadID, `TransectID`,
         Date,Year,Month,Day,
         Cape, Region, SiteCode_STARS, Site, Latitude, Longitude, SiteType,
         Transect,MeterMarking,ShoreLevelOfPoint_mMLLW, Photo,
         `Total Patches`, everything()) -> pct_cover_expanded

write_csv(pct_cover_expanded, paste0("Expanded_VT_PercentCover", Sys.Date(), ".csv"))

