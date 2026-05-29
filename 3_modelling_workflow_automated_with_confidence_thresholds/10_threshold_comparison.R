#
# ---- ANSCHAU, M., HAMILTON, G., DENMAN, S., & HOCKING, G. (2026):
# ---- CONFIDENCE THRESHOLDS: TOWARDS AN AUTOMATED WORKFLOW FOR 
# ---- UNMARKED WILDLIFE POPULATION ESTIMATION WITH CAMERA TRAP DATA
#
# ==============================================================================


# ---- R FILE 10: DETECTION HISTORY THRESHOLD TESTS ----
# ---- COMPARISON OF OUTPUTS AT EACH THRESHOLD LEVEL VS MANUAL REVIEW OUTPUTS ----


setwd("<your_home_directory_filepath>/alternate_workflow_with_confidence_thresholds")

# #create sub-directory for outputs
# dir.create("outputs")

library(dplyr)
library(janitor) #to assign row names as header
library(tidyverse)

det_hist_A <- read.csv("../workflow_for_verified_detections/5_build_unmarked_dataframe/outputs/detection_history.csv", header = TRUE) %>%
  select(-site)

det_hist_0.0 <- read.csv("outputs/detection_history_threshold_0.0.csv", header = TRUE) %>%
  select(-site)

det_hist_0.5 <- read.csv("outputs/detection_history_threshold_0.5.csv", header = TRUE) %>%
  select(-site)

det_hist_0.75 <- read.csv("outputs/detection_history_threshold_0.75.csv", header = TRUE) %>%
  select(-site)

det_hist_0.8 <- read.csv("outputs/detection_history_threshold_0.8.csv", header = TRUE) %>%
  select(-site)

#mark all weeks with no data collected (camera not operational) as NA
det_hist_A$y.2 <- replace(det_hist_A$y.2, c(13,29), NA) 
det_hist_A$y.3 <- replace(det_hist_A$y.3, c(10,13,20,21,29), NA)
det_hist_A$y.4 <- replace(det_hist_A$y.4, c(10,13,20,21,29), NA)
det_hist_A$y.5 <- replace(det_hist_A$y.5, c(10,13,17,20,21,29), NA)
det_hist_A$y.6 <- replace(det_hist_A$y.6, c(5,9,10,13,17,20,21,29,30), NA)
det_hist_A$y.7 <- replace(det_hist_A$y.7, c(5,8,9,10,13,17,20,21,29,30), NA)

det_hist_0.0$y.2 <- replace(det_hist_0.0$y.2, c(13,29), NA) 
det_hist_0.0$y.3 <- replace(det_hist_0.0$y.3, c(10,13,20,21,29), NA)
det_hist_0.0$y.4 <- replace(det_hist_0.0$y.4, c(10,13,20,21,29), NA)
det_hist_0.0$y.5 <- replace(det_hist_0.0$y.5, c(10,13,17,20,21,29), NA)
det_hist_0.0$y.6 <- replace(det_hist_0.0$y.6, c(5,9,10,13,17,20,21,29,30), NA)
det_hist_0.0$y.7 <- replace(det_hist_0.0$y.7, c(5,8,9,10,13,17,20,21,29,30), NA)

det_hist_0.5$y.2 <- replace(det_hist_0.5$y.2, c(13,29), NA) 
det_hist_0.5$y.3 <- replace(det_hist_0.5$y.3, c(10,13,20,21,29), NA)
det_hist_0.5$y.4 <- replace(det_hist_0.5$y.4, c(10,13,20,21,29), NA)
det_hist_0.5$y.5 <- replace(det_hist_0.5$y.5, c(10,13,17,20,21,29), NA)
det_hist_0.5$y.6 <- replace(det_hist_0.5$y.6, c(5,9,10,13,17,20,21,29,30), NA)
det_hist_0.5$y.7 <- replace(det_hist_0.5$y.7, c(5,8,9,10,13,17,20,21,29,30), NA)

det_hist_0.75$y.2 <- replace(det_hist_0.75$y.2, c(13,29), NA) 
det_hist_0.75$y.3 <- replace(det_hist_0.75$y.3, c(10,13,20,21,29), NA)
det_hist_0.75$y.4 <- replace(det_hist_0.75$y.4, c(10,13,20,21,29), NA)
det_hist_0.75$y.5 <- replace(det_hist_0.75$y.5, c(10,13,17,20,21,29), NA)
det_hist_0.75$y.6 <- replace(det_hist_0.75$y.6, c(5,9,10,13,17,20,21,29,30), NA)
det_hist_0.75$y.7 <- replace(det_hist_0.75$y.7, c(5,8,9,10,13,17,20,21,29,30), NA)

det_hist_0.8$y.2 <- replace(det_hist_0.8$y.2, c(13,29), NA) 
det_hist_0.8$y.3 <- replace(det_hist_0.8$y.3, c(10,13,20,21,29), NA)
det_hist_0.8$y.4 <- replace(det_hist_0.8$y.4, c(10,13,20,21,29), NA)
det_hist_0.8$y.5 <- replace(det_hist_0.8$y.5, c(10,13,17,20,21,29), NA)
det_hist_0.8$y.6 <- replace(det_hist_0.8$y.6, c(5,9,10,13,17,20,21,29,30), NA)
det_hist_0.8$y.7 <- replace(det_hist_0.8$y.7, c(5,8,9,10,13,17,20,21,29,30), NA)


#check number of NAs: should be 37
sum(is.na(det_hist_A))
sum(is.na(det_hist_0.0))
sum(is.na(det_hist_0.5))
sum(is.na(det_hist_0.75))
sum(is.na(det_hist_0.8))

### ----


#compare 0s and 1s in auto-generated histories with the manual review version
#save to create tables of true/false/NA

true0.0 <- data.frame(det_hist_A == det_hist_0.0)
sum(is.na(true0.0)) #should be 37 = correct
write.csv(true0.0, "outputs/true_false_0.0_vs_manual_review.csv")

true0.5 <- data.frame(det_hist_A == det_hist_0.5)
sum(is.na(true0.5)) #should be 37 = correct
write.csv(true0.5, "outputs/true_false_0.5_vs_manual_review.csv")

true0.75 <- data.frame(det_hist_A == det_hist_0.75)
sum(is.na(true0.75)) #should be 37 = correct
write.csv(true0.75, "outputs/true_false_0.75_vs_manual_review.csv")

true0.8 <- data.frame(det_hist_A == det_hist_0.8)
sum(is.na(true0.8)) #should be 37 = correct
write.csv(true0.8, "outputs/true_false_0.8_vs_manual_review.csv")

### ----

#so true + false (number of weeks with data) should = (231 - 37) = 194

summary(true0.0)
sum(true0.0, na.rm = TRUE)
sum(!true0.0, na.rm = TRUE)

summary(true0.5)
sum(true0.5, na.rm = TRUE)
sum(!true0.5, na.rm = TRUE)

summary(true0.75)
sum(true0.75, na.rm = TRUE)
sum(!true0.75, na.rm = TRUE)

summary(true0.8)
sum(true0.8, na.rm = TRUE)
sum(!true0.8, na.rm = TRUE)

#print output and save with snip

print(paste("At 0.0 n(TRUE) =", sum(true0.0, na.rm = TRUE), ", n(FALSE) =", sum(!true0.0, na.rm = TRUE)))
print(paste("At 0.5 n(TRUE) =", sum(true0.5, na.rm = TRUE), ", n(FALSE) =", sum(!true0.5, na.rm = TRUE)))
print(paste("At 0.75 n(TRUE) =", sum(true0.75, na.rm = TRUE), ", n(FALSE) =", sum(!true0.75, na.rm = TRUE)))
print(paste("At 0.8 n(TRUE) =", sum(true0.8, na.rm = TRUE), ", n(FALSE) =", sum(!true0.8, na.rm = TRUE)))

#summarise results of true/false comparison
result0.0 <- as.data.frame.matrix(summary(true0.0)) %>%
  slice(-c(1,4))
rownames(result0.0) <- c("false @0.0", "true @0.0")

result0.5 <- as.data.frame.matrix(summary(true0.5)) %>%
  slice(-c(1,4))
rownames(result0.5) <- c("false @0.5", "true @0.5")

result0.75 <- as.data.frame.matrix(summary(true0.75)) %>%
  slice(-c(1,4))
rownames(result0.75) <- c("false @0.75", "true @0.75")

result0.8 <- as.data.frame.matrix(summary(true0.8)) %>%
  slice(-1)
rownames(result0.8) <- c("false @0.8", "true @0.8", "sites with no data")

results_all <- rbind(result0.0, result0.5, result0.75, result0.8) %>%
  mutate(across(everything(), ~ str_remove_all(., "FALSE:"))) %>%
  mutate(across(everything(), ~ str_remove_all(., "TRUE :"))) %>%
  mutate(across(everything(), ~ str_remove_all(., "NA's :"))) %>%
  mutate(across(everything(), as.numeric))

#replace NA with 0 in first cell of non-operational row
results_all[9, 1] <- 0

#add new row number of operational sites 
#33 sites - number of NAs
results_all[paste0("sites with data", nrow(results_all) + 1), ] <- 33 - results_all[9, ]

results_all <- results_all[order(desc(rownames(results_all))), ]

write.csv(results_all, "outputs/compare_true_false.csv")

# chi-squared test
chi_table <- results_all[1:4, ]
true_match_chi <- chisq.test(chi_table)
true_match_chi
##X-squared = 1.8262, df = 18, p-value = 1
##no significant relationship

#questionable p-value
#create individual vectors for each confidence level subset
#run chi-squared test for each pair of vectors

x0.8 <- c(as.numeric(chi_table[1, ]))
x0.75 <- c(as.numeric(chi_table[2, ]))
x0.5 <- c(as.numeric(chi_table[3, ]))
x0.0 <- c(as.numeric(chi_table[4, ]))

chi1 <- chisq.test(x0.0, x0.5) #X-squared = 35, df = 30, p-value = 0.2426
chi2 <- chisq.test(x0.0, x0.75) #X-squared = 22.75, df = 20, p-value = 0.3012
chi3 <- chisq.test(x0.0, x0.8) #X-squared = 28, df = 25, p-value = 0.3079
chi4 <- chisq.test(x0.5, x0.75) #X-squared = 28, df = 24, p-value = 0.26
chi5 <- chisq.test(x0.5, x0.8) #X-squared = 35, df = 30, p-value = 0.2426
chi6 <- chisq.test(x0.75, x0.8) #-squared = 28, df = 20, p-value = 0.1094

#print results and save with snip
chi1
chi2
chi3
chi4
chi5
chi6

# cannot reject the null that there is no association
# the vectors appear to be highly associated ie. not very different
# ie. no signficant difference that could explain differences in abudance estimates

### ----


## combine [0,1] results with TRUE/FALSE results to summarise error types

# threshold 0.0

err_type_0.0 <- det_hist_0.0 %>%
  rename_with(~ sub("y.", "det.", .)) %>%
  bind_cols(true0.0) %>%
  unite("type.1", det.1, y.1, sep = ":", remove = TRUE) %>%
  unite("type.2", det.2, y.2, sep = ":", remove = TRUE) %>%
  unite("type.3", det.3, y.3, sep = ":", remove = TRUE) %>%
  unite("type.4", det.4, y.4, sep = ":", remove = TRUE) %>%
  unite("type.5", det.5, y.5, sep = ":", remove = TRUE) %>%
  unite("type.6", det.6, y.6, sep = ":", remove = TRUE) %>%
  unite("type.7", det.7, y.7, sep = ":", remove = TRUE)

table(unlist(err_type_0.0))
# lapply(err_type_0.0, table)

# 0:FALSE  0:TRUE 1:FALSE  1:TRUE   NA:NA 
#       5      17      15     157      37 

# create vector of result values (exc. NA = 37)
type <- c("false_neg", "true_neg", "false_pos", "true_pos")
vals_0.0 <- c(5, 17, 15, 157)

# threshold 0.5

err_type_0.5 <- det_hist_0.5 %>%
  rename_with(~ sub("y.", "det.", .)) %>%
  bind_cols(true0.5) %>%
  unite("type.1", det.1, y.1, sep = ":", remove = TRUE) %>%
  unite("type.2", det.2, y.2, sep = ":", remove = TRUE) %>%
  unite("type.3", det.3, y.3, sep = ":", remove = TRUE) %>%
  unite("type.4", det.4, y.4, sep = ":", remove = TRUE) %>%
  unite("type.5", det.5, y.5, sep = ":", remove = TRUE) %>%
  unite("type.6", det.6, y.6, sep = ":", remove = TRUE) %>%
  unite("type.7", det.7, y.7, sep = ":", remove = TRUE)

table(unlist(err_type_0.5))
# lapply(err_type_0.5, table)

# 0:FALSE  0:TRUE 1:FALSE  1:TRUE   NA:NA 
#      18      24       8     144      37  

# create vector of result values (exc. NA = 37)
# type <- c("false_neg", "true_neg", "false_pos", "true_pos")
vals_0.5 <- c(18, 24, 8, 144)

# threshold 0.75

err_type_0.75 <- det_hist_0.75 %>%
  rename_with(~ sub("y.", "det.", .)) %>%
  bind_cols(true0.75) %>%
  unite("type.1", det.1, y.1, sep = ":", remove = TRUE) %>%
  unite("type.2", det.2, y.2, sep = ":", remove = TRUE) %>%
  unite("type.3", det.3, y.3, sep = ":", remove = TRUE) %>%
  unite("type.4", det.4, y.4, sep = ":", remove = TRUE) %>%
  unite("type.5", det.5, y.5, sep = ":", remove = TRUE) %>%
  unite("type.6", det.6, y.6, sep = ":", remove = TRUE) %>%
  unite("type.7", det.7, y.7, sep = ":", remove = TRUE)

table(unlist(err_type_0.75))
# lapply(err_type_0.75, table)

# 0:FALSE  0:TRUE 1:FALSE  1:TRUE   NA:NA 
#      24      28       4     138      37 

# create vector of result values (exc. NA = 37)
# names <- c("false_neg", "true_neg", "false_pos", "true_pos")
vals_0.75 <- c(24, 28, 4, 138)

# threshold 0.8

err_type_0.8 <- det_hist_0.8 %>%
  rename_with(~ sub("y.", "det.", .)) %>%
  bind_cols(true0.8) %>%
  unite("type.1", det.1, y.1, sep = ":", remove = TRUE) %>%
  unite("type.2", det.2, y.2, sep = ":", remove = TRUE) %>%
  unite("type.3", det.3, y.3, sep = ":", remove = TRUE) %>%
  unite("type.4", det.4, y.4, sep = ":", remove = TRUE) %>%
  unite("type.5", det.5, y.5, sep = ":", remove = TRUE) %>%
  unite("type.6", det.6, y.6, sep = ":", remove = TRUE) %>%
  unite("type.7", det.7, y.7, sep = ":", remove = TRUE)

table(unlist(err_type_0.8))
# lapply(err_type_0.8, table)

# 0:FALSE  0:TRUE 1:FALSE  1:TRUE   NA:NA 
#      27      29       3     135      37 

# create vector of result values (exc. NA = 37)
# names <- c("false_neg", "true_neg", "false_pos", "true_pos")
vals_0.8 <- c(27, 29, 3, 135)

# combine results in dataframe
err_type_all <- as.data.frame(rbind(type, vals_0.0, vals_0.5, vals_0.75, vals_0.8)) %>%
  row_to_names(row_number = 1, remove_row = TRUE)

write.csv(err_type_all, "outputs/compare_error_types.csv")


#### ---


##chi-squared test of independence for TP, FP, TN, FN
err0.0 <- c(as.numeric(err_type_all[1, ]))
err0.5 <- c(as.numeric(err_type_all[2, ]))
err0.75 <- c(as.numeric(err_type_all[3, ]))
err0.8 <- c(as.numeric(err_type_all[4, ]))

chi_err_table <- rbind(err0.0, err0.5, err0.75, err0.8)

chi7 <- chisq.test(chi_err_table)
chi7  #X-squared = 32.891, df = 9, p-value = 0.0001395