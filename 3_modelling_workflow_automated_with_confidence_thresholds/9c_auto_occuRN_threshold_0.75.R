#
# ---- ANSCHAU, M., HAMILTON, G., DENMAN, S., & HOCKING, G. (2026):
# ---- CONFIDENCE THRESHOLDS: TOWARDS AN AUTOMATED WORKFLOWFOR 
# ---- UNMARKED WILDLIFE POPULATION ESTIMATION WITH CAMERA TRAP DATA
#
# ==============================================================================


# ---- R FILE 9d: occuRN MODELS USING AUTO-GENERATED DETECTION HISTORY @0.75 CONFIDENCE THRESHOLD ----


### FOR CAMERA TRAP DATA WITHOUT INDIVIDUAL ID
### USING occuRN FUNCTION IN 'UNMARKED' PACKAGE
### BASED ON DETECTION / NOT-DETECTION FROM REPEAT VISITS (Royle & Nichols 2003)


#set working directory
setwd("<your_home_directory_filepath>/alternate_workflow_with_confidence_thresholds")

# #create sub-directory for outputs
# dir.create("outputs")

library(dplyr) 
library(unmarked)
library(MASS)


# ---- BUILD DATAFRAME REQUIRED FOR UNMARKED PACKAGE ----


#load data
det_hist_0.75 <- read.csv("outputs/detection_history_threshold_0.75.csv", header = TRUE)  #from workflow step 8c
site_covars <- read.csv("../workflow_for_verified_detections/5_build_unmarked_dataframe/outputs/site_covariates.csv", header = TRUE)  #from workflow step 5
obs_covars <- read.csv("../workflow_for_verified_detections/5_build_unmarked_dataframe/outputs/obs_covariates.csv", header = TRUE)  #from workflow step 5


#create objects for unmarked dataframe (do not include site column)
y <- det_hist_0.75[,-1]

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


# ---- BUILD UNMARKED occuRN MODLELS ----


#base model with all covariates
fm.all <- occuRN(~ mintemp + maxtemp + rain + effort + week 
                 ~ water_m + elevation_m + slope_degrees + veg_group,
                 umf)

# ----

#model with no predictors 
fm.null <- update(fm.all, formula = ~1 ~1)

# ----

#state process model ie. constant p(det)
fm.state <- update(fm.all, formula = ~ 1
                   ~ water_m + elevation_m + slope_degrees + veg_group)

# ----

#detection process model ie. no state process
fm.det <- update(fm.all, formula = ~ mintemp + maxtemp + rain + effort + week 
                 ~ 1)

# ----

#model with maxtemp removed
fm.no.maxtemp <- update(fm.all, formula = ~ mintemp + rain + effort + week 
                        ~ water_m + elevation_m + slope_degrees + veg_group)

# ----

#model with maxtemp and week removed
fm.no.max.no.week <- update(fm.all, formula = ~ mintemp + rain + effort 
                            ~ water_m + elevation_m + slope_degrees + veg_group)

# ----

#investigate interaction between mintemp and rain 

#with week included
fm.int.min.rain <- update(fm.all, formula = ~ mintemp*rain + effort + week
                          ~ water_m + elevation_m + slope_degrees + veg_group)

# ----

#investigate interaction between mintemp and rain 
#with week excluded
fm.int.min.rain.no.week <- update(fm.all, formula = ~ mintemp*rain + effort
                                  ~ water_m + elevation_m + slope_degrees + veg_group)

# ----

#investigate interaction between elevation and slope

#with week included
fm.int.elev.slope <- update(fm.all, formula = ~ mintemp + rain + effort + week  
                            ~ water_m + elevation_m*slope_degrees + veg_group)

# ----

#with week excluded
fm.int.elev.slope.no.week <- update(fm.all, formula = ~ mintemp + rain + effort  
                                    ~ water_m + elevation_m*slope_degrees + veg_group)

# ----

#add vegetation to detection process 

#with week included
fm.veg.veg <- update(fm.all, formula = ~ mintemp + rain + effort + week + veg_group
                     ~ water_m + elevation_m + slope_degrees + veg_group)

# ----

#with week excluded
fm.veg.veg.no.week <- update(fm.all, formula = ~ mintemp + rain + effort + veg_group
                             ~ water_m + elevation_m + slope_degrees + veg_group)

# ----

#with week excluded and single climate variable (mintemp only)
fm.veg.veg.no.week.no.rain <- update(fm.all, formula = ~ mintemp + effort + veg_group
                                     ~ water_m + elevation_m + slope_degrees + veg_group)

# ----

#with week excluded and single climate variable (rain only)
fm.veg.veg.no.week.no.min <- update(fm.all, formula = ~ rain + effort + veg_group
                                    ~ water_m + elevation_m + slope_degrees + veg_group)

# ----

#with elevation*slope interaction
fm.veg.veg.elev.slope <- update(fm.all, formula = ~ mintemp + rain + effort + veg_group
                                ~ water_m + elevation_m*slope_degrees + veg_group)


#### MODEL RANKING ####

#compare full suite of models (total 14)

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
#top model = fm.veg.veg

#compare top model with null model
#p<0.05 indicates model is significantly better than the null
LRT(fm.veg.veg, fm.null)
#Chisq     DF   Pr(>Chisq)
#95.54792  9    1.246985e-16

#check VIF
vif(fm.veg.veg, 'det') #all <2
vif(fm.veg.veg, 'state') #all <2

#resave as fm1 for abundance estimation process
fm1 <- fm.veg.veg

#check summary
summary(fm1)  #all det covariates significant
#slope, veg group and distance to water all significant in state process
#AIC 177.6324


#### ---- ABUNDANCE ESTIMATION WITH occuRN ----


# back transform fm1 coefficients
exp(coef(fm1, "state"))
plogis(coef(fm1,"det"))

# FITTED MODEL PREDICTIONS
# abundance predictions modelled with log link
sum(predict(fm1, type="state") [,1]) #147.8375

# predict abundance at each site with fm1
pred_lambda <-predict(fm1, type = "state", appendData = FALSE)

# 95% confidence intervals from fitted model predictions
print(c((sum(pred_lambda$lower)), (sum(pred_lambda$upper))))
# 71.22259 313.99285

# detection probabilities modelled with logit link
mean(predict(fm1, type="det") [,1]) #0.3781042

# EMPIRICAL BAYES ESTIMATES OF ABUNDANCE AT EACH SITE 
# calculates mean, mode, CIs for abundance at each site (not a fitted model)
fm1.re <- ranef(fm1, K=50) #K not specified (maximum value of N), so it was set to 50

# empirical Bayes total abundance estimate
sum(bup(fm1.re)) #147.8371
colSums(confint(fm1.re)) #2.5%=68, 97.5%=256

# EMPIRICAL BAYES ESTIMATE OF AVERAGE ABUNDANCE with 95% conf. int.

# EBUP = empirical best unbiased predictor
EBUPmean <- bup(fm1.re, stat = "mean") #posterior mean
EBUPmode <- bup(fm1.re, stat = "mode") #posterior mode
CI <- confint(fm1.re, level = 0.95) #95% CI
RE_estimate <- rbind(BayesAvAb = c(Estimate = sum(EBUPmean), colSums(CI))/33) #/number of sites

#view output
RE_estimate
#          Estimate     2.5%    97.5%
#BayesAvAb 4.479912 2.060606 7.757576


# NON-PARAMETRIC BOOTSTRAP SIMULATIONS FOR PRECISION OF DERIVED PARAMETERS

fm1 <- nonparboot(fm1, B=1000)  # takes time to run (~10 min)

#extract variance-covariance matrix from fitted model
vcov.matrix <- vcov(fm1, method = "nonparboot")

#export matrix to .csv
write.matrix(vcov.matrix, file = "outputs/vcov_matrix_0.75.csv", sep = ",")

#back-transform linear combinations of coefficients 

#state process (3 continuous covariates plus 1 additional level of veg_group)
avg.abundance <- backTransform(linearComb(fm1, type = "state",
                                          coefficients = c(1,0,0,0,0)))
avg.abundance 

#detection process (4 continuous covariates plus 1 additional level of veg_group)
avg.det.prob <- backTransform(linearComb(fm1, type = "det",
                                         coefficients = c(1,0,0,0,0,0)))
avg.det.prob 

## bootstrap sample information propagates through to derived quantities
vcov(avg.abundance, method = "nonparboot") 

## bootstrap estimate of standard errors
SE(avg.abundance, method = "nonparboot") 


## PARAMETRIC BOOTSTRAP SIMULATIONS TO ASSESS GOODNESS OF FIT
#set function to return three fit-statistics
#highlight lines 293 to 303 and run as block
fitstats <- function(fm1) {
  observed <- getY(fm1@data)
  expected <- fitted(fm1)
  resids <- residuals(fm1)
  sse <- sum(resids^2, na.rm = TRUE)
  chisq <- sum((observed - expected)^2 / expected, na.rm = TRUE)
  freeTuke <- sum((sqrt(observed) - sqrt(expected))^2, na.rm = TRUE)
  out <- c(SSE=sse, Chisq=chisq, freemanTukey=freeTuke)
  return(out)
}
(pb<- parboot(fm1, fitstats, nsim=1000)) #takes time to run (~7 min)

#open a .pdf device to store the plot
pdf("outputs/plot_goodness_of_fit_0.75.pdf", width = 11, height = 5)

#create 1 x 3 plot matrix
par(mfrow=c(1,3))

#plot results
plot(pb, main = "", xlab = "")

# hit 'enter' to generate plots then add (values from parboot output):
title("Fit Statistics for Parametric Bootstrapped Samples
      t0(SSE) = 30.3                                                   t0(Chi-squared) = 47.9                                               t0(Freeman Tukey) = 35.0 ",
      line = -3, outer = TRUE)

#close the .pdf device
dev.off()


# ESTIMATE N-HAT WITH 1000 SIMULATIONS

#finite-sample inference for a derived parameter:
#population size in sampled area

#highlight lines 329 to 333 and run as block
Nhat <- function(fm1) {
  sum(bup(ranef(fm1, K=50)))
}
set.seed(123)# always use the same random number to 'set seed' - has no specific meaning
(parboot.N1 <- parboot(fm1, Nhat, nsim=1000)) # takes time to run (~6 min)
#Nhat confidence intervals: 2.5% = 101; 97.5% = 296 (from parboot.N1)

#compare to empirical Bayes confidence intervals
colSums(confint(fm1.re)) #2.5%=68; 97.5%=256


# ---- END OF ABUNDANCE ESTIMATION WITH AUTO-GENERATED DETECTION HISTORY @0.75 ----

