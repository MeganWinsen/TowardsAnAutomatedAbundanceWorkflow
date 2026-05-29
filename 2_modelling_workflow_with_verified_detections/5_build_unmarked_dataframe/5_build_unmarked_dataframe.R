#
# ---- ANSCHAU, M., HAMILTON, G., DENMAN, S., & HOCKING, G. (2026):
# ---- CONFIDENCE THRESHOLDS: TOWARDS AN AUTOMATED WORKFLOW FOR 
# ---- UNMARKED WILDLIFE POPULATION ESTIMATION WITH CAMERA TRAP DATA 
#
# ==============================================================================


# ---- R FILE 5: BUILD UNMARKED DATAFRAME ----


### FOR CAMERA TRAP DATA WITHOUT INDIVIDUAL ID
### USING occuRN FUNCTION IN 'UNMARKED' PACKAGE
### BASED ON DETECTION / NOT-DETECTION FROM REPEAT VISITS (Royle & Nichols 2003)

# if prompted to 'Choose Encoding' when saving this dataframe, select 'UTF-8'

#set working directory
setwd("<your_home_directory_filepath>/5_build_unmarked_dataframe")

#create sub-directory for outputs
dir.create("outputs")

#load required libraries
library(data.table)  
library(dplyr) 
library(unmarked)


# ---- SITE LEVEL COVARIATES ----


#load site covariate data
site_covars <- read.csv("../1_site_level_covars/outputs/site_covariates.csv")

head(site_covars)

#drop unwanted columns
site_covars <- subset(site_covars, select = -c(x, y, latitude, longitude))

#site_covars has 36 rows - need to drop the 3 excluded (no data) camera sites, ie. 18, 58, 86
site_covars <- subset(site_covars, ! site %in% c("18","58","86"))
site_covars$site

#check factor levels in veg_group
class(site_covars$veg_group)# veg_group is a character

#change veg_group to factor
site_covars$veg_group <- as.factor(site_covars$veg_group)

#first check level names / order
levels(site_covars$veg_group)

#check number of times each level is used
summary(site_covars$veg_group)

#combine groups used only [2,2] times
levels(site_covars$veg_group) <- list(
  modified = ("Modified"),
  scrubHeathOtherNatural = c("Scrub / heath", "Non-eucalypt", "Other natural"))

summary(site_covars$veg_group)

#reorder columns to put veg_group last
site_covars <- site_covars[,c("site","elevation_m", "slope_degrees", "water_m", "veg_group")]

head(site_covars)

write.csv(site_covars, "outputs/site_covariates.csv", row.names = F)


# ---- OBSERVATION LEVEL COVARIATES ----


#load survey effort data
effort <- read.csv("../2_obs_level_covars/outputs/effort.csv", header = TRUE)

head(effort)

#load weeks data
weeks <- read.csv("../2_obs_level_covars/outputs/weeks.csv", header = TRUE)

head(weeks)

# load climate data
climate <- read.csv("../2_obs_level_covars/outputs/climate_covars.csv")

head(climate)

#combine all observation level covariates
#use left-join by site to to ensure merged data is correctly matched 
obs_covars <- climate %>%
  left_join(effort, by="site") %>%
  left_join(weeks, by="site")

head(obs_covars)

#export to .csv
write.csv(obs_covars, "outputs/obs_covariates.csv", row.names = F)

#combine all data

#load summary of observations per visit per site
obs <- read.csv("../4_detection_analysis/outputs/obs.csv") 

all_df_obs <- obs %>%
  left_join(site_covars, by="site") %>%
  left_join(obs_covars, by="site")

head(all_df_obs)

#export to .csv
write.csv(all_df_obs, "outputs/complete_data_with_independent_obs.csv", row.names = FALSE)


#create detection history from site by week summary of independent observations
#change all values > 0 to 1 to signify detection in that week, omitting site column
#leave all values = 0 as 0 to signify non-detection 

det_hist <- obs %>%
  mutate(across(-site, ~pmin(., 1)))

#check results
det_hist

#save as .csv
write.csv(det_hist, "outputs/detection_history.csv", row.names = FALSE)

all_df_det <- det_hist %>%
  left_join(site_covars, by="site") %>%
  left_join(obs_covars, by="site")

head(all_df_det)

#export to .csv
write.csv(all_df_det, "outputs/complete_data_with_detection_history.csv", row.names = FALSE)


# ---- BUILD DATAFRAME REQUIRED FOR UNMARKED PACKAGE ----


## create y object for unmarked dataframe (do not include site column)
y <- det_hist[,-1]

siteCovs <- site_covars[,-1]

obsCovs <- list(mintemp = obs_covars[,c("mintemp.1", "mintemp.2", "mintemp.3", "mintemp.4",
                                        "mintemp.5", "mintemp.6", "mintemp.7")],
                maxtemp = obs_covars[,c("maxtemp.1", "maxtemp.2", "maxtemp.3", "maxtemp.4",
                                        "maxtemp.5", "maxtemp.6", "maxtemp.7")],
                rain = obs_covars[,c("rain.1", "rain.2", "rain.3", "rain.4",
                                     "rain.5", "rain.6", "rain.7")],
                effort = obs_covars[,c("effort.1", "effort.2", "effort.3", "effort.4",
                                       "effort.5", "effort.6", "effort.7")],
                week = obs_covars[,c("week.1", "week.2", "week.3", "week.4",
                                     "week.5", "week.6", "week.7")])

#put the elements together
umf_unscaled <- unmarkedFrameOccu(y = y, siteCovs = siteCovs, obsCovs = obsCovs)

#view summary
summary(umf_unscaled)

#save again for scaling
umf <- umf_unscaled

# standardise observation level covariates
obsCovs(umf) <- scale(obsCovs(umf))

#view summary
summary(umf)

# standardise the continuous site level covariates
sc <- siteCovs(umf)
sc[,1:3] <- scale(sc[,1:3])
siteCovs(umf) <- sc
summary(umf)


# ---- SAVE ENVIRONMENT SO THAT THE UNMARKED DATAFRAME (umf) ----
# ---- CAN BE ACCESSED FOR MODEL BUILDING ----


# ==============================================================================


# ---- NEXT STEP: Go to "6_build_occuRN_models" ----
