#
# ---- ANSCHAU, M., HAMILTON, G., DENMAN, S., & HOCKING, G. (2026):
# ---- CONFIDENCE TTHRESHOLDS: TOWARDS AN AUTOMATED WORKFLOW FOR 
# ---- UNMARKED WILDLIFE POPULATION ESTIMATION WITH CAMERA TRAP DATA 
#
# ==============================================================================


# ---- R FILE 3: SUMMARISE AUTOMATED DETECTION PROCESS ----
#
#
#set working directory
setwd("<your_home_directory_filepath>/3_summarise_automated_detection_performance")

#create sub-directory for outputs
dir.create("outputs")

#load required libraries
library(data.table)  
library(plyr)
library(dplyr) 
library(tidyr)
library(forcats)

#load detection data

###NOTE: "detections_final.csv" has not been provided
###see "sample_detections_reviewed.csv" for an example of the data and data format

dets <- fread("../detections_final.csv",
               select = c("site", "label", "description", "note"))

head(dets)

#check class of all variables
lapply(dets, class)

#change all variables to factor
col_names <- names(dets)
dets[,col_names] <- lapply(dets[, ..col_names] , factor)

lapply(dets, class)

head(dets)

#add "type" column based on "description" column
dets$type <- ifelse(dets$note == "duplicate", "duplicate",
                     ifelse(dets$description == "false positive", "false positive",
                            ifelse(dets$description == "false negative", "false negative",
                                   ifelse(dets$description == "true positive", "true positive",
                                          ifelse(dets$description == "misclassification", "misclassification", "other")))))


#exclude detections where "type" = other
dets <- dets[dets$type != "other",]

head(dets)

#change label numbers to fauna names

#check "label" factor levels
levels(dets$label)
#[1] "1"  "2"  "4"  "6"  "7"  "8"  "9"  "11" "12" "13" "14"

#add new factor level, i.e "no label"
dets$label = factor(dets$label, levels=c(levels(dets$label), "no label"))

#convert all NA's to 88
dets$label[is.na(dets$label)] = "no label"

#check levels again
levels(dets$label)
#[1] "1"  "2"  "4"  "6"  "7"  "8"  "9"  "11" "12" "13" "14" "no label"

class(dets$label)

#assign new label names
dets <- dets %>%
  mutate(
    label = fct_recode(as.factor(label),
                       "macropod" = "1",
                       "wombat" = "2",
                       "tas devil" = "4",
                       "deer" = "6",
                       "cattle" = "7",
                       "sheep" = "8",
                       "quoll" = "9",
                       "person" = "11",
                       "possum" = "12",
                       "crow" = "13",
                       "bird" = "14",
                       "no label" = "no label")
  )

#check output
head(dets)

#summarise by site without class labels
dets.sum <- dets %>%
  group_by(site, type) %>%
  tally() %>%
  group_by(site) 

#convert site summary to wide format and create columns for weeks
wide.dets.sum <- pivot_wider(data = dets.sum, id_cols = "site",
            names_from = "type", values_from = "n")

#check
wide.dets.sum

#export to .csv
write.csv(wide.dets.sum, "outputs/auto_detections_wide_summary.csv", row.names = FALSE)

#summarise by site with class labels
dets.sum.labels <- dets %>%
  group_by(site, label, type) %>%
  tally() %>%
  group_by(site) 

#check
dets.sum.labels

#export to .csv
write.csv(dets.sum.labels, "outputs/auto_detections_detailed_summary.csv", row.names = FALSE)

# ==============================================================================



# ---- NEXT STEP: Go to "4_detection_analysis"
