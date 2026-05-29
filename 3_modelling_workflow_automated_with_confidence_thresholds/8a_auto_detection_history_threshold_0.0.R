#
# ---- ANSCHAU, M., HAMILTON, G., DENMAN, S., & HOCKING, G. (2026):
# ---- CONFIDENCE THRESHOLDS: TOWARDS AN AUTOMATED WORKFLOW FOR 
# ---- UNMARKED WILDLIFE POPULATION ESTIMATION WITH CAMERA TRAP DATA
#
# ==============================================================================


# ---- R FILE 8a: AUTO-GENERATED DETECTION HISTORY WITH 0.0 CONFIDENCE LEVEL THRESHOLD ----


#set working directory
setwd("<your_home_directory_filepath>/alternate_workflow_with_confidence_thresholds")

#create sub-directory for outputs
dir.create("outputs")

library(dplyr)
library(tidyr)
library(tidyverse)
library(lubridate)
library(data.table)

#the detections log produced by the automated detection process in .txt format 
#should have been manually resaved in .csv format (as "auto_detections_raw.csv")
#with a header row added with column names a-j


# ---- LOAD AND FORMAT UNVERIFIED AUTOMATED DETECTION OUTPUT ----

#load required columns and clean data (may take several minutes)
dat0.0 <- read.csv("auto_detections_raw.csv") %>%
  select(b, c, d, e, f) %>%
  rename(site = b,
         frame = c,
         timestamp = d,
         label = e,
         certainty = f) %>%
  filter(label == 1) %>%                    #label 1 = macropod
  mutate(site = gsub("\\D", " ", site),     #drop everything except numbers
         site = as.numeric(site),           #change to numeric
         frame = gsub("\\D", " ", frame),
         frame = as.numeric(frame))
  
head(dat0.0)

#specify datetime format
dat0.0$timestamp <- as.POSIXct(dat0.0$timestamp, 
                                format = "%d/%m/%Y %H:%M")
#then create new columns for date and time
dat0.0 <- dat0.0 %>%
  mutate(
    date = format(as.Date(timestamp),
                  format = "%d/%m/%Y"),
    time = format(as.POSIXct(dat0.0$timestamp), 
                  format = "%H:%M")
  )

head(dat0.0)

class(dat0.0$date) #character

#convert new date column to date format
dat0.0$date <- as.Date(dat0.0$date, format = "%d/%m/%Y")

#filter for survey period date range
dat0.0 <- dat0.0 %>%
  dplyr::filter(between(date, as.Date("2022-10-17"), as.Date("2022-12-04")))

#calculate lag between frames in seconds
dat0.0$lagsecs <- dat0.0$timestamp - lag(dat0.0$timestamp)
head(dat0.0)

#drop the word 'secs'
dat0.0$lagsecs <- gsub("secs", " ", dat0.0$lagsecs)

#change to numeric
dat0.0$lagsecs <- as.numeric(dat0.0$lagsecs)

#add lagmins column by dividing lagsecs by 60
dat0.0$lagmins <- dat0.0$lagsecs / 60
head(dat0.0)


# ---- CALCULATE COUNT OF INDEPENDENT OBSERVATIONS ----


#calculate difference in frame numbers from one image to the next
dat0.0$framediff <- dat0.0$frame - lag(dat0.0$frame)

#check new column
head(dat0.0)

#create 'Count' column
#initially all macropods are count = 1
dat0.0$count <- 1

###CALCULATE TOTAL COUNT FOR EACH SITE / FRAME COMBINATION

#combine site and frame number columns in new column
dat0.0$siteframe <- paste(dat0.0$site, dat0.0$frame)

head(dat0.0) #check new column

#change to factor
dat0.0$siteframe <- as.factor(dat0.0$siteframe)
class(dat0.0$siteframe)

#add column to calculate max count for each SiteFrame
dat0.0$max <- with(dat0.0, 
                   ave(count, siteframe,
                       FUN = sum))
#check summary
head(dat0.0, 50)


#---- 'FOR LOOP' TO CALCULATE MAX COUNT PER SEQUENCE ----
#---- BASED ON 60 MINUTE INTERVAL ----

#highlight lines 121-136 and run as block
j=1

for (i in 1:nrow(dat0.0)) {
  print(i)
  if(i>1){
    delta_time <- dat0.0$lagmins[i]
    if (abs(delta_time)>60){
      j<-j+1
      dat0.0$sequencenum[i] <-j
    }else {
      dat0.0$sequencenum[i] <-j
    }
  } else {
    dat0.0$sequencenum[i] <- 1
  }
}

#check
head(dat0.0, 20)

#add column for max independent observations from sequences
dat0.0$indobs <- NA

#define sequences
sequences <- unique(dat0.0$sequencenum)

#highlight lines 148-154 and run as block
for(y in 1:length(sequences)) {
  current_sequence <-sequences[y]
  dat_seq <- dat0.0[which(dat0.0$sequencenum ==current_sequence),]
  max_count <- max(dat_seq$max)
  first_seq<- which(dat0.0$sequencenum ==current_sequence)[1]
  dat0.0$indobs[first_seq] <- max_count
}

#check
head(dat0.0, 100)

#sum of independent observations from raw automated detection output
sum(dat0.0$indobs, na.rm = TRUE)

#save as "max_count.csv" to review for sense check
write.csv(dat0.0, "outputs/max_count_threshold_0.0.csv", row.names = FALSE) 

#create summary of independent obs per week for each site

#first assign week numbers
#start with ISO week numbers and convert to survey week numbers

dat0.0 <- dat0.0 %>%
  mutate(iso = isoweek(date)) %>% 
  mutate(week = case_when(
    iso == 42 ~ 1,
    iso == 43 ~ 2,
    iso == 44 ~ 3,
    iso == 45 ~ 4,
    iso == 46 ~ 5,
    iso == 47 ~ 6,
    iso == 48 ~ 7
  ))

#change week number to factor and append with "y."
dat0.0 <- dat0.0 %>%
  mutate(week = as.factor(paste0("y.",week)))

ind_obs_by_week <- dat0.0 %>%
  group_by(site, week) %>%
  summarise(total = sum(indobs, na.rm = TRUE))

head(ind_obs_by_week)

#check total
sum(ind_obs_by_week$total)

#change to wide format (tidyr)
ind_obs_week_wide <- ind_obs_by_week %>%
  arrange(site, week) %>%
  pivot_wider(
    names_from = week, # new header names
    values_from = total,
    names_sort = TRUE)  # new column values  

#identify sites with zero detections that are missing from the summary

#first make data frame of site names for comparison
site_names <- read.csv("../workflow_for_verified_detections/start_end_dates.csv") %>%
  select(site)

#then change ind_obs_week_wide$site to integer to allow  comparison
ind_obs_week_wide$site <- as.integer(ind_obs_week_wide$site)
missing_sites <- anti_join(site_names, ind_obs_week_wide, by = "site")

#check result
missing_sites  #all correctly identified

#drop compare column
missing_sites$compare <- NULL

#create columns for weekly samples 
new_cols <- c("y.1", "y.2", "y.3", "y.4", "y.5", "y.6", "y.7")

#add new columns with all zero values
missing_sites[new_cols] <- 0

#add missing site rows to wide summary
ind_obs_week_wide<- bind_rows(ind_obs_week_wide, missing_sites) %>%
  arrange(site)

#save csv
write.csv(ind_obs_week_wide, "outputs/independent_obs_threshold_0.0.csv", row.names = FALSE)

#now convert site by week summary to detections / non-detections [1,0]
det_by_week <- ind_obs_week_wide %>%
  replace(is.na(ind_obs_week_wide), 0)

head(det_by_week) 

det_by_week <- det_by_week %>%
  mutate_if(
    is.numeric, ~1 * (. > 0))

head(det_by_week)

#save csv
write.csv(det_by_week, "outputs/detection_history_threshold_0.0.csv", row.names = FALSE)


#### ==========================================

