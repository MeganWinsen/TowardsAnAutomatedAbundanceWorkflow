#
# ---- ANSCHAU, M., HAMILTON, G., DENMAN, S., & HOCKING, G. (2026):
# ---- CONFIDENCE THRESHOLDS: TOWARDS AN AUTOMATED WORKFLOW FOR 
# ---- UNMARKED WILDLIFE POPULATION ESTIMATION WITH CAMERA TRAP DATA
#
# ==============================================================================


# ---- R FILE 4: ANALYSIS OF DETECTIONS FROM CAMERA TRAP DATA ----


### There are 2 inputs to this process:

### 1. "../detections_final.csv" (see Appendix S1) - a summary of the manual review 
##     of the automated wildlife detections predicted by the deep-learning ensemble.

##     This process will use the first 5 of 11 columns of the detections summary:

##         "site" = camera trap site ID,

##         "frame" = the image number extracted from the image file name, 

##         "timestamp" = date and time of capture of the image reviewed, 

##         "label" = the class label assigned to the image signifiying the fauna type

##         "description" = result of the manual review,
##             ie. true/false positive, false negative, duplicate, misclassification.

### 2. "../start_end_dates.csv" - a spreadsheet containing the camera deployment dates at each site
##     with 3 columns: "site", "start", "end".


# ----


#set working directory
setwd("<your_home_directory_filepath>/4_detection_analysis")

#create sub-directory for outputs
dir.create("outputs")

library(dplyr)
library(ggplot2)
library(lubridate)
library(overlap)
library(readr)
library(tidyverse)


#load detection data

###NOTE: "detections_final.csv" has not been provided
###see "sample_detections_reviewed.csv" for an example of the data and data format

data <- read.csv("../detections_final.csv", header = T)
head(data)

#drop unwanted columns
data <- data[-c(4, 6:11)]
head(data) 

#check data classification
sapply(data, class) #site needs to be a factor
data$site <- as.factor(data$site)

#check raw site tally (sense check)
summary(data$site)

# add species column based on 'description' column
data$species <- ifelse(data$description == "true positive", "macropod",
                       ifelse(data$description == "false negative", "macropod",
                              ifelse(data$description == "misclassification", "macropod", "other")))

# check first 25 entries
head(data$species, 25)

# create new dataframe with only macropods
detections <- data[data$species == "macropod",]
head(detections)

#create date and time columns from timestamp
#timestamp is currently a factor

#first specify datetime format
detections$timestamp <- as.POSIXct(detections$timestamp, 
                                   format = "%d/%m/%Y %H:%M")

#then split into new columns
detections$date <- as.Date(detections$timestamp)
detections$time <- format(as.POSIXct(detections$timestamp), 
                          format = "%H:%M")
head(detections)

#calculate delta time columns (difference in time between images)
#this gives delta time in seconds
detections$delta.time.secs <- detections$timestamp - lag(detections$timestamp)
head(detections)

#get rid of the word 'secs'
detections$delta.time.secs <- gsub("secs", " ", detections$delta.time.secs)

#change to numeric
detections$delta.time.secs <- as.numeric(detections$delta.time.secs)

#add delta.time.mins column by dividing secs by 60
detections$delta.time.mins <- detections$delta.time.secs / 60
head(detections)


# ---- CALCULATE INITIAL COUNT OF INDEPENDENT OBSERVATIONS ----


#check class of frame variable
class(detections$frame) #integer = ok

#calculate difference in frame numbers from one image to the next
detections$framediff <- detections$frame - lag(detections$frame)

#check new column
head(detections)

#create 'count' column
#initially all macropods are count = 1
detections$count <- 1

###CALCULATE TOTAL COUNT FOR EACH SITE / FRAME COMBINATION

#combine site and frame number columns in new column
detections$site.frame <- paste(detections$site,
                               detections$frame)

head(detections) #check new column

#check data class
class(detections$site.frame) 

#change to factor
detections$site.frame <- as.factor(detections$site.frame)
class(detections$site.frame)

#add column to calculate max count for each site.frame
detections$max <- with(detections,
                       ave(count, site.frame,
                           FUN = sum))
#check summary
head(detections, 50)


#---- 'FOR LOOP' TO CALCULATE MAX COUNT PER SEQUENCE ----
#---- BASED ON 60 MINUTE INTERVAL ----

#highlight and run lines 148-163 all together
j=1

for (i in 1:nrow(detections)) {
  print(i)
  if(i>1){
    delta_time <- detections$delta.time.mins[i]
    if (abs(delta_time)>60){
      j<-j+1
      detections$sequence.num[i] <-j
    }else {
      detections$sequence.num[i] <-j
    }
  } else {
    detections$sequence.num[i] <- 1
  }
}

#check
head(detections, 20)

#add column for max independent observations from sequences
detections$ind.obs <- NA

#define sequences
sequences <- unique(detections$sequence.num)

#highlight and run lines 176-182 all together
for(y in 1:length(sequences)) {
  current_sequence <-sequences[y]
  dat_seq <- detections[which(detections$sequence.num ==current_sequence),]
  max_count <- max(dat_seq$max)
  first_seq<- which(detections$sequence.num ==current_sequence)[1]
  detections$ind.obs[first_seq] <- max_count
}

#check
head(detections, 100)

#save as "max_count.csv" to review for sense check
write.csv(detections, "outputs/max_count.csv", row.names = FALSE) 


#---- CREATE DATA SUMMARIES ----

#first assign week numbers to 7-day sampling occasions (per ISO-8601)
#refer to https://www.epochconverter.com/weeks/2022
#(substitute whatever year is required)

# #if necessary (eg. if some cameras were programmed incorrectly) set all year values to 2022
# #to ensure ISO week is assigned correctly
# year(detections$date) = 2022

#add ISO week numbers based on date
detections$week <- isoweek(detections$date)
head(detections)

##SUMMARY 1. Observations per site and week

week_summary <- aggregate(cbind(ind.obs) ~
                            site + week,
                          sum,
                          data = detections)

#check data class of week variable
class(week_summary$week) #currently an integer

#convert Week to factor
week_summary$week <- as.factor(week_summary$week)

#convert table to wide format and create columns for weeks
wide_summary <- reshape(week_summary, 
                        idvar = "site", 
                        timevar = "week", 
                        direction = "wide")

#check
wide_summary

#identify sites with zero detections that are missing from the summary

#first make data frame of site names for comparison
site <- levels(detections$site)
site <- as.data.frame(site)

#missing sites have "compare"=FALSE and "ind.obs"=NA
wide_summary <- transform(
  merge(cbind(wide_summary, compare = TRUE), site, all = TRUE),
  compare = !is.na(compare)
)

#check results
wide_summary

#drop "compare" column
wide_summary <- within(wide_summary, rm(compare))

#check data types
lapply(wide_summary, class)

#"ind.obs" columns are numeric so replace NAs with zeroes
wide_summary[is.na(wide_summary)] <- 0

#check results
wide_summary

#export to .csv
write.csv(wide_summary, "outputs/wide_summary.csv", row.names = FALSE)

##SUMMARY 2. Subset only weeks in study period 

#subset required weeks (in this case ISO week 42 to 48)
obs <- dplyr::select(wide_summary, site, ind.obs.42:ind.obs.48)
head(obs)

##CHECK!!
###if needed, add columns for weeks with no observations and populate with zeroes

#replace column names with visit numbers
##EDIT THIS STEP ACCORDING TO THE NUMBER OF VISITS IN THE SURVEY PERIOD
names(obs) <- c("site", "y.1", "y.2", "y.3", "y.4", "y.5", "y.6", "y.7")
head(obs)

#check class of all columns
lapply(obs, class)

#change site to factor
obs$site <- as.factor(obs$site)

#"y." columns are all integers so replace NAs with 0
obs[is.na(obs)] <- 0
head(obs)

#order rows by ascending site number
obs <- arrange(obs, site)
obs$site

#export to .csv
write.csv(obs, "outputs/obs.csv", row.names=F)


#summary 3. independent observations per site from all sampling occasions
site_summary <- data.frame(site = obs$site,
                            ind.obs = apply(obs[2:8], 1, sum))

#check
site_summary

#export to .csv
write.csv(site_summary, "outputs/site_summary.csv", row.names = FALSE)


#---- ACTIVITY PATTERN FROM TIME STAMP DATA ----


#subset independent observations and time by site
time <- dplyr::select(detections, c("site", "timestamp", "ind.obs"))
head(time)

#remove frames with ind.obs of 0 and NA
time <- na.omit(time)
time <- time %>% filter(time[,3]>0)
head(time)

class(time$timestamp) # should be POSIXct and POSIXt
# #if timestamp is a factor:
# #specify datetime format
# time$timestamp <- as.POSIXct(time$timestamp, 
#                              format = "%d/%m/%Y %H:%M")

#split into new columns
time$date <- as.Date(time$timestamp)
time$time <- format(as.POSIXct(time$timestamp), 
                    format = "%H:%M")

head(time)
class(time$time) #still character

#workaround: extract times from date
t2<-format(time$timestamp, format = "%H:%M:%S")
head(t2)

#convert time to seconds
time$tsec <- period_to_seconds(hms(t2))
head(time)

#multiply seconds column by pi/43200 
time$rads <- time$tsec*(pi/43200)
head(time)


### COMPARE ACTIVITY VS VEG TYPES

#add column with veg type

#first create list of site names (factor levels) that occur on modified land
veg_list <- c("4","7","65","67","68","72","81","84","85","86","91","96")

time <- time %>%
  mutate(veg = if_else(site %in% veg_list,
                       "Modified", "Scrub-heath / other natural"))
head(time)

#create separate 'time' dataframes for each veg type
time_mod <- time %>%
  filter(veg == "Modified")  #638 rows (independent obs)

head(time_mod) 

time_scrub <- time %>%
  filter(veg == "Scrub-heath / other natural")  #1070 rows (independent obs)

head(time_scrub)

#activity plot in overlap package
#sunrise/sunset times = 06:04, 20:11 (AEDT)
#based on mid-survey 10 November 2022 (https://geodesyapps.ga.gov.au/sunrise)

#open a .pdf device to store the plot
pdf("outputs/plot_activity_pattern_modified_vs_scrub.pdf")

overlapPlot(time_mod$rads, time_scrub$rads,
            extend = NULL,
            linecol = c("tomato", "springgreen4"), 
            linety = c(1, 1), 
            linewidth = c(2, 2),
            olapcol = "lemonchiffon",
            main = "",
            xlab = "Time of day (Australian Eastern Daylight Time)")
#add lines to show sunrise / sunset times (convert minutes to decimal)
abline(v=c(6.07, 20.18), lty=3, lwd=2)
#add a subtitle below the plot
title(sub = "Dotted lines indicate sunrise (06:04) and sunset (20:11) on 10 November 2022", 
      cex.sub = 0.8)
#add legend
legend("top", legend = c("Modified land", "Scrub-heath / other"), 
       col = c("tomato", "springgreen4"), lty = c(1, 1), lwd = 2)

#close the .pdf device
dev.off()

#estimate the coefficient of overlapping
#per Schmid and Schmidt (2006) 
#https://www.researchgate.net/publication/4732904_Nonparametric_Estimation_of_the_Coefficient_of_Overlapping-Theory_and_Empirical_Application
#use estimator delta4 because both plots are based on >75 samples

overlap_coeff <- overlapEst(time_mod$rads, time_scrub$rads)
overlap_coeff


# ---- RELATIVE ABUNDANCE INDICES (RAI) ----

##This step requires a manually constructed summary of the
##camera trap deployment start and end dates at each site.


#load dates data
rai <- read.csv("../start_end_dates.csv",header = T) 
head(rai)

#calculate number of operational days at each site
rai$days <- (as.Date(as.character(rai$end), format="%d/%m/%Y")-
  as.Date(as.character(rai$start), format="%d/%m/%Y")) +1

#check
rai

#drop "days" from days column
rai$days <- gsub(" days", " ", rai$days)

#check class of days
class(rai$days)#character

#change days to numeric
rai$days <- as.numeric(rai$days)

#add count data
rai <- merge(rai, site_summary)

#check
rai

#calculate RAI - may be 'NA' if zero camera days
rai$rai <- (rai$ind.obs/rai$days)

#check
rai

#calculate summary stats
sum(rai$ind.obs, na.rm = TRUE)
sum(rai$day)
min(rai$rai)
max(rai$rai)
mean(rai$rai, na.rm = TRUE)
sd(rai$rai, na.rm = TRUE)
length <- length(rai$site)
std.err.rai <- sd(rai$rai, na.rm = TRUE) / sqrt(length(rai)-1)
std.err.rai



# ==============================================================================



# ---- NEXT STEP: Go to "5_build_unmarked_dataframe"