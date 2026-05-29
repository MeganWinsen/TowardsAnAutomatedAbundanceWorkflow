#
# ---- ANSCHAU, M., HAMILTON, G., DENMAN, S., & HOCKING, G. (2026):
# ---- CONFIDENCE THRESHOLDS: TOWARDS AN AUTOMATED WORKFLOW FOR 
# ---- UNMARKED WILDLIFE POPULATION ESTIMATION WITH CAMERA TRAP DATA
#
# ==============================================================================


# ---- R FILE 6: BUILD UNMARKED occuRN MODLELS ----


### FOR CAMERA TRAP DATA WITHOUT INDIVIDUAL ID
### USING occuRN FUNCTION IN 'UNMARKED' PACKAGE
### BASED ON DETECTION / NOT-DETECTION FROM REPEAT VISITS (Royle & Nichols 2003)

# if prompted to 'Choose Encoding' when saving this dataframe, select 'UTF-8'

#set working directory
setwd("<your_home_directory_filepath>/6_build_unmarked_occuRN_models")

#create sub-directory for outputs
dir.create("outputs")

#load required libraries
library(unmarked)
library(dplyr)
library(ggplot2)


# ---- LOAD SAVED ENVIRONMENT FROM 5_build_unmarked_dataframe.R
# ---- TO ACCESS THE UNMARKED DATAFRAME (umf)


# ---- BUILD MODELS ----


#~. will include every variable
#~1 will not include any variables, ie. only constant coefficients will be included in the model

# ----

#base model with all covariates
fm.all <- occuRN(~ mintemp + maxtemp + rain + effort + week 
                 ~ water_m + elevation_m + slope_degrees + veg_group,
                 umf)

summary(fm.all) #all det covariates highly significant
#only intercept significant in state process

vif(fm.all, 'det') #maxtemp >4
#mintemp   maxtemp      rain    effort      week 
#1.278433  4.093200    2.739278 1.067781   2.104334  

vif(fm.all, 'state') #all < 2

# ----

#model with no predictors 
fm.null <- update(fm.all, formula = ~1 ~1)

summary(fm.null)

# ----


#state process model ie. constant p(det)
fm.state <- update(fm.all, formula = ~ 1
                   ~ water_m + elevation_m + slope_degrees + veg_group)

summary(fm.state) #only intercept is significant

vif(fm.state, 'state') #all < 2

# ----

#detection process model ie. no state process
fm.det <- update(fm.all, formula = ~ mintemp + maxtemp + rain + effort + week 
                 ~ 1)

summary(fm.det) #all covariates highly significant

vif(fm.det, 'det') #maxtemp >4
#mintemp  maxtemp     rain   effort     week 
#1.267020 4.014984 2.686550 1.071338 2.090782   

# ----

#model with maxtemp removed
fm.no.maxtemp <- update(fm.all, formula = ~ mintemp + rain + effort + week 
                        ~ water_m + elevation_m + slope_degrees + veg_group)

summary(fm.no.maxtemp) #all det covariates highly significant
#only intercept significant in state process

vif(fm.no.maxtemp, 'det') #all <2

vif(fm.no.maxtemp, 'state') #all < 2

# ----

#model with maxtemp and week removed
fm.no.max.no.week <- update(fm.all, formula = ~ mintemp + rain + effort 
                        ~ water_m + elevation_m + slope_degrees + veg_group)

summary(fm.no.max.no.week) #all det covariates highly significant
#only intercept significant in state process
#lower AIC than only maxtemp removed

vif(fm.no.max.no.week, 'det') #all <2

vif(fm.no.max.no.week, 'state') #all < 2

# ----

#investigate interaction between mintemp and rain 

#with week included
fm.int.min.rain <- update(fm.all, formula = ~ mintemp*rain + effort + week
                  ~ water_m + elevation_m + slope_degrees + veg_group)

summary(fm.int.min.rain) #all det covariates highly significant
#only intercept significant in state process
#higher AIC than previous

vif(fm.int.min.rain, 'det') #all <2

vif(fm.int.min.rain, 'state') #all < 2

# ----

#investigate interaction between mintemp and rain 
#with week excluded
fm.int.min.rain.no.week <- update(fm.all, formula = ~ mintemp*rain + effort
                          ~ water_m + elevation_m + slope_degrees + veg_group)

summary(fm.int.min.rain.no.week) #all det covariates highly significant
#only intercept significant in state process, p(slope)=0.5984
#lower AIC than previous

vif(fm.int.min.rain.no.week, 'det') #all <2

vif(fm.int.min.rain.no.week, 'state') #all < 2

# ----

#investigate interaction between elevation and slope

#with week included
fm.int.elev.slope <- update(fm.all, formula = ~ mintemp + rain + effort + week  
                  ~ water_m + elevation_m*slope_degrees + veg_group)

summary(fm.int.elev.slope) #all det covariates highly significant
#only intercept significant in state process
#higher AIC than previous

vif(fm.int.elev.slope, 'det') #all < 2

vif(fm.int.elev.slope, 'state') #all < 2 

# ----

#with week excluded
fm.int.elev.slope.no.week <- update(fm.all, formula = ~ mintemp + rain + effort  
                            ~ water_m + elevation_m*slope_degrees + veg_group)

summary(fm.int.elev.slope) #all det covariates highly significant
#only intercept significant in state process
#same AIC as previous

vif(fm.int.elev.slope.no.week, 'det') #all < 2

vif(fm.int.elev.slope.no.week, 'state') #all < 2 

# ----

#add vegetation to detection process 

#with week included
fm.veg.veg <- update(fm.all, formula = ~ mintemp + rain + effort + week + veg_group
                             ~ water_m + elevation_m + slope_degrees + veg_group)
 
summary(fm.veg.veg) #all det covariates highly significant
#intercept and slope now significant in state process
#third lowest AIC so far

vif(fm.veg.veg, 'det') #all <2

vif(fm.veg.veg, 'state') #all <2

# ----

#with week excluded
fm.veg.veg.no.week <- update(fm.all, formula = ~ mintemp + rain + effort + veg_group
                     ~ water_m + elevation_m + slope_degrees + veg_group)

summary(fm.veg.veg.no.week) #all det covariates highly significant
#intercept and slope significant in state process
#lowest AIC so far

vif(fm.veg.veg.no.week, 'det') #all <2

vif(fm.veg.veg.no.week, 'state') #all <2

# ----

#with week excluded and single climate variable (mintemp only)
fm.veg.veg.no.week.no.rain <- update(fm.all, formula = ~ mintemp + effort + veg_group
                             ~ water_m + elevation_m + slope_degrees + veg_group)

summary(fm.veg.veg.no.week.no.rain) #all det covariates highly significant
#intercept and slope significant in state process
#lowest AIC so far

vif(fm.veg.veg.no.week.no.rain, 'det') #all <2

vif(fm.veg.veg.no.week.no.rain, 'state') #all <2

# ----

#with week excluded and single climate variable (rain only)
fm.veg.veg.no.week.no.min <- update(fm.all, formula = ~ rain + effort + veg_group
                                     ~ water_m + elevation_m + slope_degrees + veg_group)

summary(fm.veg.veg.no.week.no.min) #all det covariates highly significant
#intercept and slope significant in state process
#slightly lower AIC than previous lowest

vif(fm.veg.veg.no.week.no.min, 'det') #all <2

vif(fm.veg.veg.no.week.no.min, 'state') #all <2

# ----

#with elevation*slope interaction
fm.veg.veg.elev.slope <- update(fm.all, formula = ~ mintemp + rain + effort + veg_group
                      ~ water_m + elevation_m*slope_degrees + veg_group)

summary(fm.veg.veg.elev.slope) #all det covariates highly significant
#only intercept significant to state process
#second lowest AIC

vif(fm.veg.veg.elev.slope, 'det') #all <2

vif(fm.veg.veg.elev.slope, 'state') #elev*slope >2

# ----

#### MODEL RANKING ####

#compare null and all models with all vif <2 in both processes (total 14)

list <- fitList(null = fm.null,
                full = fm.all,
                state = fm.state,
                det = fm.det,
                no.maxtemp = fm.no.maxtemp,
                no.max.no.week  = fm.no.max.no.week,
                int.min.rain  = fm.int.min.rain,
                int.min.rain.no.week  = fm.int.min.rain.no.week,
                int.elev.slope  = fm.int.elev.slope,
                int.elev.slope.no.week = fm.int.elev.slope.no.week,
                veg.veg = fm.veg.veg,
                veg.veg.no.week  = fm.veg.veg.no.week,
                veg.veg.no.week.no.rain  = fm.veg.veg.no.week.no.rain,
                veg.veg.no.week.no.min  = fm.veg.veg.no.week.no.min)
 

#compare all models to the null
model_selection <- modSel(list, nullmod="null")
model_selection
#veg.veg.no.week.no.rain has lowest AIC (148.99)  
#next two models have ΔAIC<2  
#nine models within .95 cumulative AIC weight
#seven models share best Rsq (0.86) including top model

(export <- as(model_selection, "data.frame"))
write.table(export, file = "outputs/model_selection.csv", sep = ",", row.names = FALSE)

selection_table <- read.csv("outputs/model_selection.csv", header=T)


#export reduced table to include in report
names(selection_table)
selection_table_sub <- selection_table[, c(2,34,36:40)]

#update column names suitable for publishable table
names(selection_table_sub) <- c("Model", "nParameters", "AIC", "\u394 AIC",
                                "AIC weight", "R-squared", "Cumulative AIC weight")
#check output
selection_table_sub

#export to .csv
write.csv(selection_table_sub, "outputs/model_selection_table_for_report.csv", row.names = F)



#### LIKELIHOOD RATIO TEST ####
# p<0.05 indicates model is significantly better than the null

# compare 3 top ranked models with null model

#model 1
LRT(fm.veg.veg.no.week.no.rain, fm.null)
#Chisq     DF   Pr(>Chisq)
#64.67874  7    1.7448e-11  # confirmed as top model

#model 2
LRT(fm.veg.veg.no.week.no.min, fm.null)
#Chisq    DF   Pr(>Chisq)
#64.27302  7   2.104888e-11   

#model 3
LRT(fm.veg.veg.no.week, fm.null)
#Chisq     DF   Pr(>Chisq)
#64.92467  8    4.994481e-11

#model 7 (Rsq=0.863)
LRT(fm.veg.veg, fm.null)
#Chisq     DF   Pr(>Chisq)
#65.04813  9    1.411955e-10


# ----

#first-ranked model confirmed as top model

#resave as fm1 for abundance estimation process
fm1 <- fm.veg.veg.no.week.no.rain

#check summary
summary(fm1)

# ==============================================================================



# ---- NEXT STEP: Go to "7_estimate_unmarked_population"

