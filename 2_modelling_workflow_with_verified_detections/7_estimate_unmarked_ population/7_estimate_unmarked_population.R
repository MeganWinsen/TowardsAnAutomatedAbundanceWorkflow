#
# ---- ANSCHAU, M., HAMILTON, G., DENMAN, S., & HOCKING, G. (2026):
# ---- CONFIDENCE THRESHOLDS: TOWARDS AN AUTOMATED WORKFLOW FOR 
# ---- UNMARKED WILDLIFE POPULATION ESTIMATION WITH CAMERA TRAP DATA
#
# ==============================================================================


# ---- R FILE 7: ESTIMATE UNMARKED POPULATION ----


### FOR CAMERA TRAP DATA WITHOUT INDIVIDUAL ID
### USING occuRN FUNCTION IN 'UNMARKED' PACKAGE
### BASED ON DETECTION / NOT-DETECTION FROM REPEAT VISITS (Royle & Nichols 2003)

# if prompted to 'Choose Encoding' when saving this dataframe, select 'UTF-8'

#set working directory
setwd("<your_home_directory_filepath>/7_estimate_unmarked_ population")

#create sub-directory for outputs
dir.create("outputs")

library(unmarked)
library(ggplot2)
library(ggcorrplot)
library(MASS)

#set black and white theme for all plots
theme_set(new = theme_bw())

#the top model from STEP 6 has already been resaved as "fm1"
# fm1 <- fm.veg.veg.no.week.no.rain

# back transform fm1 coefficients
exp(coef(fm1, "state"))
plogis(coef(fm1,"det"))

# predict abundance at each site with fm1
pred_lambda <-predict(fm1, type = "state", appendData = TRUE)
pred_lambda$type <- "lambda"

write.table(pred_lambda, file = "outputs/a_priori_predicted_abundance.csv",
            sep = ",", row.names = FALSE)

# predict detection probability at each site and visit with fm1
pred_r_ij <-predict(fm1, type = "det", appendData = TRUE)
pred_r_ij$type <- "r_ij"

write.table(pred_r_ij, file = "outputs/a_priori_predicted_det_prob.csv",
            sep = ",", row.names = FALSE)


### POPULATION ESTIMATES FROM A PRIORI MODEL PREDICTIONS

# abundance predictions (lambda {i} modelled with log link) with fm1
sum(predict(fm1, type="state") [,1]) #142.208

# 95% confidence intervals from a priori predictions
print(c((sum(pred_lambda$lower)), (sum(pred_lambda$upper))))
#

# detection probabilities (r_{ij} modelled with logit link) with fm1
mean(predict(fm1, type="det") [,1]) #0.4782656


#### EXAMINE RELATIONSHIPS WITH PLOTS ####

# continuous state (site-level) covariates

#open a .pdf device to store the plot
pdf("outputs/plot_abundance_vs_continuous_site_covariates.pdf", width = 11, height = 8)

#first create a 2 x 2 plotting matrix
par(mfrow=c(2,2))

#plt effects vs a priori predicted abundance
plotEffects(fm1, "state", "water_m")
plotEffects(fm1, "state", "elevation_m")
plotEffects(fm1, "state", "slope_degrees")

#close the .pdf device
dev.off()

# factor type state (site-level) covariate
# the only factor-type covariate
my_title <- (expression(paste("", italic("A priori"), " predicted macropod abundance vs vegetation type")))
my_y_title <- (expression(paste("", italic("A priori"), " predicted abundance")))

ggplot(data=pred_lambda, aes(x=veg_group, y=Predicted, fill = veg_group)) +
  geom_bar(stat = "identity") +
  scale_fill_discrete(labels=c("Modified", "Scrub-heath / other natural")) +
  scale_x_discrete(labels=c("Modified", "Scrub-heath / other natural")) +
  # ggtitle(my_title) +
  xlab("Vegetation type") +
  ylab(my_y_title) +
  labs(fill = "")

#use ggsave to save last plot drawn
ggsave(file="outputs/plot_abundance_vs_vegetation.pdf")    

#sum predicted abundance by veg_group
pred_by_veg <- as.data.frame(tapply(pred_lambda$Predicted, pred_lambda$veg_group, FUN=sum))
names(pred_by_veg) <- c("predicted")
pred_by_veg$proportion <- (pred_by_veg$predicted)/(sum(pred_by_veg$predicted))
pred_by_veg

#export to .csv
write.csv(pred_by_veg, "outputs/propotion_abundance_by_veg.csv", row.names = T)

#is the difference in proportions significant?
test <- chisq.test((pred_by_veg$predicted), # predicted abundance totals
                   p = c(1/3, 2/3)) # expected proportions based on 11/33 and 22/33 sites
test 
#the difference in proportions is highly signficant
#X-squared = 19.121, df = 1, p-value = 1.227e-05

#########################################


# EMPIRICAL BAYES ESTIMATES OF ABUNDANCE AT EACH SITE 

# ranef function (p. 113):

# "computes the conditional abundance distribution
# given the data and the estimates of the fixed effects
# Pr (N(i) = k|y(ij), psi.hat(i), r.hat(ij)) k = 0, 1, . . . , K"

# calculates mean, mode, CIs for abundance at each site
# not a fitted model
fm1.re <- ranef(fm1, K=50) #K not specified (maximum value of N), so it was set to 50

show(fm1.re)
plot(fm1.re)

# random effects (Bayes) total abundance estimate
sum(bup(fm1.re)) #142.2086
colSums(confint(fm1.re)) #2.5%=63, 97.5%=254

# EMPIRICAL BAYES ESTIMATE OF AVERAGE ABUNDANCE with 95% conf. int.
# EBUP = empirical best unbiased predictor
EBUPmean <- bup(fm1.re, stat = "mean") #posterior mean
EBUPmode <- bup(fm1.re, stat = "mode") #posterior mode
CI <- confint(fm1.re, level = 0.95) #95% CI
RE_estimate <- rbind(BayesAvAb = c(Estimate = sum(EBUPmean), colSums(CI))/33) #/number of sites


#view output
RE_estimate
#          Estimate     2.5%    97.5%
#BayesAvAb 4.309351 1.909091 7.69697


#########################################


# NON-PARAMETRIC BOOTSTRAP

# nonparboot function (p.67-68):

# "Calling nonparboot on an unmarkedFit returns the original unmarkedFit,
# with the bootstrap samples added on. 
# Then subsequent calls to vcov with the argument method="nonparboot" 
# will use these bootstrap samples. 
# Additionally, standard errors of derived estimates from either linearComb
# or backTransform can be instructed to use bootstrap samples
# by providing the argument method = "nonparboot"."

fm1 <- nonparboot(fm1, B=1000)  # takes time to run (~9 min)

#extract variance-covariance matrix from fitted model
vcov.matrix <- vcov(fm1, method = "nonparboot")

#export matrix to .csv
write.matrix(vcov.matrix, file = "outputs/vcov_matrix.csv", sep = ",")

#plot correlation matrix with colors and labels
cor.mat <- stats::cov2cor(vcov.matrix)
ggcorrplot(cor.mat, hc.order = TRUE, type = "lower", lab = TRUE)

#back-transform linear combinations of coefficients 
#c = list comprising 1 for the intercept, and a 0 for each continuous covariate 
#plus each additional (not base) level of any factors

#state process (3 continuous covariates plus 1 additional level of veg_group)
avg.abundance <- backTransform(linearComb(fm1, type = "state",
                                          coefficients = c(1,0,0,0,0)))
#output
avg.abundance 

#detection process (2 continuous covariates plus 1 additional level of veg_group)
avg.det.prob <- backTransform(linearComb(fm1, type = "det",
                                         coefficients = c(1,0,0,0)))

#output
avg.det.prob 

## bootstrap sample information propagates through to derived quantities
vcov(avg.abundance, method = "nonparboot") 

## bootstrap estimate of standard errors
SE(avg.abundance, method = "nonparboot") 

# continue with bootstrapping
# assess goodness of fit
parboot(fm1)

SSE(fm1)

#set function to return three fit-statistics
#highlight lines 212 to 222 and run as block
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
pdf("outputs/plot_goodness_of_fit.pdf", width = 11, height = 5)

#create 1 x 3 plot matrix
par(mfrow=c(1,3))

#plot results
plot(pb, main = "", xlab = "")

# hit 'enter' to generate plots then add (values from parboot output):
title("Fit Statistics for Parametric Bootstrapped Samples
      t0(SSE) = 26.9                                                   t0(Chi-squared) = 49.4                                               t0(Freeman Tukey) = 29.9 ",
      line = -3, outer = TRUE)

#close the .pdf device
dev.off()


# ---- ESTIMATE N-HAT WITH 1000 SIMULATIONS ----

#finite-sample inference for a derived parameter:
#population size in sampled area

#highlight lines 248 to 252 and run as block
Nhat <- function(fm1) {
  sum(bup(ranef(fm1, K=50)))
}
set.seed(123)# always use the same random number to 'set seed' - has no specific meaning
(parboot.N1 <- parboot(fm1, Nhat, nsim=1000)) # takes time to run (~6 min)
#Nhat confidence intervals: 2.5% = 97; 97.5% = 307 (from parboot.N1)

#compare to empirical Bayes confidence intervals
colSums(confint(fm1.re)) #2.5%=63; 97.5%=254


# ---- END OF UNMARKED LATENT ABUNDANCE ESTIMATION PROCESS ----

