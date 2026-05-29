# TowardsAnAutomatedAbundanceWorkflow
This repository contains code files that provide a semi-automated workflow for producing a relative abundance estimation from camera trap data, as presented in: "Confidence thresholds: Towards an automated workflow for unmarked wildlife population modelling with camera trap data"

## Automated wildlife classification
The first stage of the workflow incorporates the [1_automated_wildlife_classification_process]( 1_automated_wildlife_classification_process/) in which an ensemble of common computer vision algorithms is trained to identify 15 classes of fauna from a large volume of camera trap images. A sample of the output is provided in sample_detections_raw.csv.<br/>
Relevant files are located in the [auto_classification](auto_classification/) directory.


## R scripts for covariate extraction, detection analysis, model building and abundance estimation

The [2_modelling_workflow_with_verified_detections](2_modelling_workflow_with_verified_detections/) directory contains a separate directory for each step in the workflow. A sub-directory called 'outputs' will be created within each of these directories for storing the outputs of each step. The scripts are written so that the workflow calls on the output of previous steps where required.
The [2_modelling_workflow_with_verified_detections](2_modelling_workflow_with_verified_detections /) directory also contains:  
```
camera_points.csv = camera trap site names and geospatial coordinates
start_end_dates.csv = first and last operational dates for each camera trap
sample_detections_reviewed.csv* = a sample of the verified automated detection output which incorporates the results of manual verification

*NOTE: the verified detections from our case study (“detections_final.csv” in the workflow) is not available for sharing
(see the publication's "Supporting information" for further detail).
```

## Covariate extraction from spatial proxies
The first two scripts can be run prior to completion of the automated image classification and verification, in preparation for the latent abundance modelling that follows.

### 1_site_level_covars  
The R script in this directory uses the geospatial coordinates of the camera traps to establish covariate values for elevation, slope, vegetation type and distance to nearest water source.

Relevant spatial data should be sourced and saved to a sub-directory called "inputs" prior to running the scripts. For our case study, we downloaded the following spatial layers from [Tasmanian Government LIST open data](https://listdata.thelist.tas.gov.au/opendata/):
* LIST Tasmania 25 Metre Digital Elevation Model - King Island Municipality
* LIST Contours 10m - KIng Island Municipality
* LIST Hydrographic LInes - King Island Municipality
* NCH Tasveg 4.0 - King Island Municipality
* King Island shapefile (provided with each of the datasets listed above)

### 2_ obs_level_covars
The R script in this directory uses the geospatial coordinates and operational dates of the camera traps to extract values for minimum temperature, maximum temperature and total rainfall for each weekly sampling occasion.  It also uses the operational dates of the camera traps to establish covariate values for survey effort (number of operational camera trap days) per sample and the week number associated with each.

Temperature and rainfall observation data for our case study were downloaded from the [Australian Government Bureau of Meteorology Climate Data Online](https://listdata.thelist.tas.gov.au/opendata/) and saved to the source file directory:
* Daily minimum temperature obs from BOM King Island Airport weather station (IDCJAC0011_098017_2022_Data.csv)
* Daily maximum temperature obs from BOM King Island Airport weather station (IDCJAC0010_098017_2022_Data.csv)
* Daily rainfall observations from Naracoopa weather station  (IDCJAC0009_098004_2022_Data.csv)

## Wrangling the automated detection output
The next two steps in the workflow organise, format and analyse the automated detection output which incorporates the results of a manual review. These steps produce a tally of independent observations per sampling occasion at each site that can be used directly in the automated modelling process.

### 3_automated_detection_performance
The R script in this directory produces summaries of the automated detection performance at each camera site.

### 4_detection_analysis
The R script in this directory subsets and further organises the automated detection output to allow independent observations (at least 60 minutes apart) to be identified and summarised. These observations are then used to estimate relative abundance indices at each camera site and create an activity pattern for the whole survey period.

## Population estimation with the *unmarked* package<br/>

Citation:<br/> 
Fiske, I., & Chandler, R. (2011). unmarked: An R Package for Fitting Hierarchical Models of Wildlife Occurrence and Abundance.<br/>
Journal of Statistical Software, 43(10), 1 - 23. [https://doi.org/10.18637/jss.v043.i10](https://doi.org/10.18637/jss.v043.i10)

### 5_build_unmarked_dataframe
The R script in this directory unites the summary of independent observations with the site-level and observation-level covariates. Weekly observations are then converted to detection [1] and non-detection [0] labels to build the dataframe required to build Royle & Nichols (2003) latent abundance models (*occuRN* function) in the *unmarked* package

### 6_build_unmarked_occuRN_models
The R script in this directory builds a suite of *unmarked* models with the *occuRN* function. The model suite will vary with each study, but the steps for calculation and comparison of variance inflation factors is indicative. The suite of candidate models is then evaluated which allows a top model to be selected.

### 7_estimate_unmarked_population
The R script in this directory uses the selected (top) model to estimate the latent abundance of our target population.

## Workflow automation with classification confidence level thresholds
The [3_modelling_workflow_automated_with_confidence_thresholds](3_modelling_workflow_automated_with_confidence_thresholds/) directory contains a set of scripts that explore the application of automated classification confidence level thresholds to circumvent the need for manual verification, which is resource intensive and in some cases infeasible due to data volume.<br/> 
8a, b, c, d: The first set of scripts produce automatically generated detection histories directly from the raw (unverified) automated detection output, using a range of confidence level thresholds to subset the detections.<br/>
9a, b, c, d: The second set of scripts substitutes the auto-generated detection histories into the *occuRN* abundance estimation workflow in the *unmarked* R package in place of the detection history that was updated by manual verification.<br/>
The final 10_threshold_comparison script compares and analyses the outputs produced by the auto-generated detection histories.
