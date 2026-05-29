#
# ---- ANSCHAU, M., HAMILTON, G., DENMAN, S., & HOCKING, G. (2026):
# ---- CONFIDENCE THRESHOLDS: TOWARDS AN AUTOMATED WORKFLOW FOR 
# ---- UNMARKED WILDLIFE POPULATION ESTIMATION WITH CAMERA TRAP DATA 
#
# ==============================================================================


# ---- R FILE 2: SPATIAL ANALYSIS - OBSERVATION LEVEL COVARIATES ----
#
#
setwd("<your_home_directory_filepath>/2_obs_level_covars")

#create sub-directory for outputs
dir.create("outputs")

#load required libraries
library(dplyr)
library(tidyr)
library(tidyverse)
library(lubridate)


# ---- SURVEY EFFORT COVARIATE ----


#load dates data
dates <- read.csv("../start_end_dates.csv", header = T)
head(dates)

#add columns for ISO week of start and end dates
dates$week_start <- isoweek(dates$start)
dates$week_end <- isoweek(dates$end)
head(dates)

dates$days <- (as.Date(as.character(dates$end), format="%d/%m/%Y")-
                 as.Date(as.character(dates$start), format="%d/%m/%Y")) +1
head(dates)

#drop "days" from days column, check class and change to numeric
dates$days <- gsub(" days", " ", dates$days)
class(dates$days)
dates$days <- as.numeric(dates$days)

#check output
head(dates)

#add column with end date of ISO week 42 ie. 23/10/2022
dates$end_42 <- rep(as.Date("23/10/2022", format="%d/%m/%Y"))

#check results
head(dates)

#calculate number of operational days (out of 7) for "effort.1"
#NB. this is ok because all deployments started in ISO week 42
dates$effort.1 <- (as.Date(as.character(dates$end_42), format="%Y-%m-%d")-
                     as.Date(as.character(dates$start), format="%d/%m/%Y")) +1

#check for sites where camera stopped before end of first week ie. 23/10/22
dates$effort.1 <- ifelse(dates$days <7, dates$days, dates$effort.1)

#check all entries
dates

#calculate survey effort per sampling occasion (visit) of 7 days
dates$effort.2 <- ifelse(dates$days <14, ((dates$days) - (dates$effort.1)), 7)
dates$effort.3 <- ifelse(dates$days <21, ((dates$days) - ((dates$effort.1) + (dates$effort.2))), 7)
dates$effort.4 <- ifelse(dates$days <28, ((dates$days) - ((dates$effort.1) + (dates$effort.2) 
                                                          + (dates$effort.3))), 7)
dates$effort.5 <- ifelse(dates$days <35, ((dates$days) - ((dates$effort.1) + (dates$effort.2) +
                                                            (dates$effort.3) + (dates$effort.4))), 7)
dates$effort.6 <- ifelse(dates$days <42, ((dates$days) - ((dates$effort.1) + (dates$effort.2) +
                                                            (dates$effort.3) + (dates$effort.4) +
                                                            (dates$effort.5))), 7)
dates$effort.7 <- ifelse(dates$days <49, ((dates$days) - ((dates$effort.1) + (dates$effort.2) +
                                                            (dates$effort.3) + (dates$effort.4) +
                                                            (dates$effort.5) + (dates$effort.6))), 7)

#create new data frame with only site and effort columns
effort <- dates[, c(1, 8:14)]

#check
head(effort)

#export to .csv
write.csv(effort, "outputs/effort.csv", row.names=F)


# ---- ISO WEEK COVARIATE ----

#create dataframe for week variable based on ISO week numbers
weeks <- data.frame(effort$site)
head(weeks)

#rename "effort.site" column to "site"
colnames(weeks)[1] <- "site"
colnames(weeks)

#add columns to enter ISO week number for each visit
#from visit.1 in ISO week 42
#to visit.7 in ISO week 48
weeks[,"week.1"] <- 42
weeks[,"week.2"] <- 43
weeks[,"week.3"] <- 44
weeks[,"week.4"] <- 45
weeks[,"week.5"] <- 46
weeks[,"week.6"] <- 47
weeks[,"week.7"] <- 48

head(weeks)

#export to .csv
write.csv(weeks, "outputs/weeks.csv", row.names=F)


# ---- RAINFALL AND MINIMUM / MAXIMUM TEMPERATURE COVARIATES ----


### daily rainfall obs from BOM Naracoopa weather station ###

dat <- read.csv("IDCJAC0009_098004_2022_Data.csv", 
                header = TRUE)

rain_daily <- dat %>%
  mutate(date_str = paste (Year, Month, Day, sep = "-")) %>%   # concatenate date columns
  mutate(raindate = as.Date(date_str)) %>%                     # format as date
  filter(raindate > as.Date("2022-10-16")                      # subset rows for date range
         & raindate < as.Date("2022-12-05")) %>%
  select(raindate,Rainfall.amount..millimetres.) %>%           # subset date and rain columns
  setNames(c("date", "rain")) %>%                              # rename columns
  rowid_to_column(var = "day") %>%                             # add column of day numbers
  mutate(week = case_when(                                     # add column of week numbers
    day < 8 ~ as.numeric(1),
    day >= 8 & day < 15 ~ as.numeric(2),
    day >= 15 & day < 22 ~ as.numeric(3),
    day >= 22 & day < 29 ~ as.numeric(4),
    day >= 29 & day < 36 ~ as.numeric(5),
    day >= 36 & day < 43 ~ as.numeric(6),
    day >= 43 & day < 50 ~ as.numeric(7)) %>%
      factor(levels = c("1", "2", "3", "4", "5", "6", "7"))) # week as factor for grouping

head(rain_daily, 20)

# calculate weekly rainfall totals
rain_weekly <- rain_daily %>%
  group_by(week) %>%
  summarise(weekrain = sum(rain))

rain_weekly

#change to wide format (tidyr)
rain_weekly_wide <- pivot_wider(rain_weekly, names_from = week, names_prefix = "rain.", 
                                values_from = weekrain)
rain_weekly_wide

# create column of site names
sites <- effort$site

rain_weekly_wide <- rain_weekly_wide %>%
  mutate(site = NA) %>%                             # create new site column
  relocate(site, .before = 1) %>%                   # move new column to start
  add_row(site = 2:33) %>%                          # add empty rows for number of sites
  mutate(across(everything(), ~ first(.))) %>%      # copy first row values to all cells in columns
  mutate(site = sites)                              # replace site values from site names vector


### daily minimum temperature obs from BOM King Island Airport weather station ###

dat1 <- read.csv("IDCJAC0011_098017_2022_Data.csv", 
                 header = TRUE)

mintemp_daily <- dat1 %>%
  mutate(date_str = paste (Year, Month, Day, sep = "-")) %>%  # concatenate date columns
  mutate(tempdate = as.Date(date_str)) %>%                    # format as date
  filter(tempdate > as.Date("2022-10-16")                     # subset rows for date range
         & tempdate < as.Date("2022-12-05")) %>%
  select(tempdate,Minimum.temperature..Degree.C.) %>%         # subset date and mintemp columns
  setNames(c("date", "mintemp")) %>%                          # rename columns
  rowid_to_column(var = "day") %>%                            # add column of day numbers
  mutate(week = case_when(                                    # add column of week numbers
    day < 8 ~ as.numeric(1),
    day >= 8 & day < 15 ~ as.numeric(2),
    day >= 15 & day < 22 ~ as.numeric(3),
    day >= 22 & day < 29 ~ as.numeric(4),
    day >= 29 & day < 36 ~ as.numeric(5),
    day >= 36 & day < 43 ~ as.numeric(6),
    day >= 43 & day < 50 ~ as.numeric(7)) %>%
      factor(levels = c("1", "2", "3", "4", "5", "6", "7")))  # week as factor for grouping

head(mintemp_daily, 20)
tail(mintemp_daily, 20)

# calculate weekly minimum temperature
mintemp_weekly <- mintemp_daily %>%
  group_by(week) %>%
  summarise(weekmin = min(mintemp, na.rm = TRUE))  #remove NA values if any

mintemp_weekly

#change to wide format (tidyr)
mintemp_weekly_wide <- pivot_wider(mintemp_weekly, names_from = week, names_prefix = "mintemp.", 
                                   values_from = weekmin)
mintemp_weekly_wide

# # create column of site names
# sites <- effort$site

mintemp_weekly_wide <- mintemp_weekly_wide %>%
  mutate(site = NA) %>%                             # create new site column
  relocate(site, .before = 1) %>%                   # move new column to start
  add_row(site = 2:33) %>%                          # add empty rows for number of sites
  mutate(across(everything(), ~ first(.))) %>%      # copy first row values to all cells in columns
  mutate(site = sites)                              # replace site values from site names vector


### daily maximum temperature obs from BOM King Island Airport weather station ###

dat2 <- read.csv("IDCJAC0010_098017_2022_Data.csv", 
                 header = TRUE)

maxtemp_daily <- dat2 %>%
  mutate(date_str = paste (Year, Month, Day, sep = "-")) %>%  # concatenate date columns
  mutate(tempdate = as.Date(date_str)) %>%                    # format as date
  filter(tempdate > as.Date("2022-10-16")                     # subset rows for date range
         & tempdate < as.Date("2022-12-05")) %>%
  select(tempdate,Maximum.temperature..Degree.C.) %>%         # subset date and maxtemp columns
  setNames(c("date", "maxtemp")) %>%                          # rename columns
  rowid_to_column(var = "day") %>%                            # add column of day numbers
  mutate(week = case_when(                                    # add column of week numbers
    day < 8 ~ as.numeric(1),
    day >= 8 & day < 15 ~ as.numeric(2),
    day >= 15 & day < 22 ~ as.numeric(3),
    day >= 22 & day < 29 ~ as.numeric(4),
    day >= 29 & day < 36 ~ as.numeric(5),
    day >= 36 & day < 43 ~ as.numeric(6),
    day >= 43 & day < 50 ~ as.numeric(7)) %>%
      factor(levels = c("1", "2", "3", "4", "5", "6", "7")))  # week as factor for grouping

head(maxtemp_daily, 20)
tail(maxtemp_daily, 20)

# calculate weekly minimum temperature
maxtemp_weekly <- maxtemp_daily %>%
  group_by(week) %>%
  summarise(weekmax = max(maxtemp, na.rm = TRUE)) #remove NA values if any

maxtemp_weekly

# change to wide format (tidyr)
maxtemp_weekly_wide <- pivot_wider(maxtemp_weekly, names_from = week, names_prefix = "maxtemp.", 
                                   values_from = weekmax)
maxtemp_weekly_wide

# # create column of site names
# sites <- effort$site

maxtemp_weekly_wide <- maxtemp_weekly_wide %>%
  mutate(site = NA) %>%                             # create new site column
  relocate(site, .before = 1) %>%                   # move new column to start
  add_row(site = 2:33) %>%                          # add empty rows for number of sites
  mutate(across(everything(), ~ first(.))) %>%      # copy first row values to all cells in columns
  mutate(site = sites)                              # replace site values from site names vector


### combine all climate data in wide format ###
clim_weekly_wide <- rain_weekly_wide %>%
  left_join(mintemp_weekly_wide, by = "site") %>%
  left_join(maxtemp_weekly_wide, by = "site")


clim_weekly_wide

# save as csv
write.csv(clim_weekly_wide, "outputs/climate_covars.csv", 
          fileEncoding = "ISO-8859-1", row.names=F)


# ==============================================================================


# ---- NEXT STEP: Go to "3_summarise_automated_detection_process"


