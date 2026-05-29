#
# ---- ANSCHAU, M., HAMILTON, G., DENMAN, S., & HOCKING, G. (2026):
# ---- CONFIDENCE THRESHOLDS: TOWARDS AN AUTOMATED WORKFLOW FOR 
# ---- UNMARKED WILDLIFE POPULATION ESTIMATION WITH CAMERA TRAP DATA
#
# ==============================================================================


# ---- R FILE 1: SITE LEVEL COVARS ----
#
#
#set working directory
setwd("<your_home_directory_filepath>/1_site_level_covars")

#create sub-directory for outputs
dir.create("outputs")

#load required libraries
library(cowplot)
library(dplyr)
library(ggplot2)
library(sf)
library(terra)
library(tidyterra)

#set black and white theme for all plots
theme_set(new = theme_bw())

#load camera points from .csv (= data frame)
data <- read.csv("../camera_points.csv")

#inspect data
data

#plot camera points
plot(data)

#define geographic coordinate systems 
#find EPSG codes at https://spatialreference.org

#use geographic coordinate system (degrees) to map with lat/long
gcs_coord_ref <- "EPSG:4326"

#use projected coordinate system when calculating distance / area
utm_coord_ref <- "EPSG:28355"


# ---- MAP CAMERA LOCATIONS ----

#create SpatVector class object from data
pts_gcs <-  vect(data, geom = c("longitude", "latitude"), crs = gcs_coord_ref)

#for later
pts_utm <- project(pts_gcs, utm_coord_ref)

#inspect pts
pts_gcs
plot(pts_gcs)

#create convex hull around camera points for plotting
convex_gcs <- convHull(pts_gcs)
plot(convex_gcs)

#add a buffer for mapping
buffer_gcs <- buffer(convex_gcs, 100)

#define the extent of the convex hull
extent <- ext(convex_gcs)

#save the extent as a spatVector
box <- vect(extent, crs=gcs_coord_ref)

#also project to EPSG:28355 UTM first
convex_utm <- project(convex_gcs, utm_coord_ref)

#add a buffer to facilitate covariate extraction at edges
buffer_utm <- buffer(convex_utm, 100)


#map camera points (gcs) with convex hull and save map as object
map_pts <-ggplot() + 
  geom_spatvector(data=buffer_gcs, fill="darkseagreen1",alpha=0.25, 
                  color = "magenta", linetype="3313", size=1)+
  geom_spatvector(data = pts_gcs, shape = 18, size = 1.5, fill = "darkgreen", color = "darkgreen") 


#check map
map_pts

#use ggsave to save last plot drawn
ggsave(file="outputs/map_camera_points.pdf", 
       plot = map_pts, 
       device = cairo_pdf, 
       width = 100, 
       height = 145, 
       units = "mm")


# ---- CREATE INSET MAP ----

#read in King Island shapefile for inset map
kingIsland <- vect("LIST_DEM_25M_KING_ISLAND/municipality_king_island.shp")

#simple plot
plot(kingIsland)

#check coordinate system 
crs(kingIsland, describe = T) #GDA94/MGAzone55:EPSG28355 (UTM projected)

#resave as kingIsland_utm
kingIsland_utm <- kingIsland
crs(kingIsland_utm, describe = T)

#save again in EPSG:4326 (gcs)
kingIsland_gcs <- project(kingIsland, gcs_coord_ref)
crs(kingIsland_gcs, describe = T)

#tell R to forget the original object name
rm(kingIsland)

#create inset map with extent box and save as object
inset <- ggplot() +
  geom_spatvector(data = kingIsland_gcs, color = "black", fill = "seagreen", lwd=0.5) +
  geom_spatvector(data = box, color = "magenta", fill = NA, lwd=1) + 
  theme_void()+
  #add border to the inset
  theme(
    panel.border = element_rect(fill = NA, colour = "black"),
    plot.background = element_rect(fill ="blue")
  )

#check inset map
inset

#use cowplot::ggdraw to draw a layer on top of an existing ggplot
map_pts_inset <- ggdraw() +
  draw_plot(map_pts) +
  draw_plot(inset,
            height = 0.2,
            x = 0.36,
            y = 0.69) #check pdf: this position may change when saved!!

map_pts_inset

#ggsave saves the last plot drawn
#ggsave2 is specifically for cowplot
ggsave2(file="outputs/map_camera_points_with_inset.pdf", 
        plot = map_pts_inset, 
        device = cairo_pdf, 
        width = 125, #check pdf: ensure x labels are not cut off
        height = 145, 
        units = "mm")


# ==============================================================================


# ---- LOAD SPATIAL PROXIES AND CREATE MAPS (USE GEO. COORDINATE SYSTEM)


# ---- ELEVATION COVARIATE ----

#read in the elevation data with rast()
elev <- rast("LIST_DEM_25M_KING_ISLAND/list_dem_25m_king_island.asc")

#check coordinate system
crs(elev, describe = T) #no coord reference
elev_gcs <- project(elev, gcs_coord_ref)
crs(elev_gcs, describe = T)

#crop with buffered hull to remove rows and columns to reduce raster extent
elev_crop_gcs <- crop(elev_gcs, buffer_gcs)

#simple plot to visually check alignment
plot(elev_crop_gcs)
plot(pts_gcs, add=T)

#check spatraster details
elev_crop_gcs #small resolution values ok because still in degrees

#get summary stats - will use a sample because dataset is large 
#so wrap the summary function with values() to use ALL the values in the dataset
summary(values(elev_crop_gcs)) #save with snip

#write raster to file to enable reloading
#set the GeoTIFF tag for NoDataValue to -9999, the National Ecological Observatory Network’s (NEON) standard NoDataValue
writeRaster(elev_crop_gcs, "outputs/raster_elevation.tif", filetype="GTiff", overwrite=T, NAflag=-9999)

#add contour lines
contours <- vect("LIST_10M_CONTOURS_KING_ISLAND/list_10m_contours_king_island.shp")

#check coordinate system
crs(contours, describe = T)#GDA94/MGAzone55:EPSG28355 (UTM projected)

#resave as contours_utm
contours_utm <- contours
crs(contours_utm, describe = T)

#save again in EPSG:4326 (gcs)
contours_gcs <- project(contours, gcs_coord_ref)
crs(contours_gcs, describe = T)

#tell R to forget the original object name
rm(contours)

#crop with buffered hull to remove rows and columns to reduce raster extent
contours_crop_gcs <- crop(contours_gcs, buffer_gcs)

#simple plot to visually check alignment
plot(contours_crop_gcs)
plot(pts_gcs, add=T)

#plot cropped elevation and contours in ggplot
map_elev <- ggplot() +
  geom_spatraster(data = elev_crop_gcs) +
  #use color bar that is colorblind-friendly
  scale_fill_viridis_c(option = "cividis", direction = -1) +
  theme(legend.position = c(0.20, 0.25),
        legend.title=element_text(size=7), legend.text=element_text(size=7)) +
  labs(fill = "Elevation (m)") +
  geom_spatvector(data = contours_crop_gcs, color = "grey20", lwd = 0.5) +
  geom_spatvector(data = pts_gcs, size = 1.5, color ="yellow", fill = "yellow") + 
  geom_spatvector(data = buffer_gcs, fill=NA, color="black", lwd = 0.5) +
  # ggtitle("Elevation in Lavinia study area", subtitle = "with 10m contour lines")+
  coord_sf()

map_elev

#save plot in portrait layout
ggsave(filename="outputs/map_elevation.pdf", 
       plot = map_elev, 
       device = cairo_pdf, 
       width = 100, 
       height = 145, 
       units = "mm")


# ---- SLOPE COVARIATE ----

#calculate slope from original elevation data (gcs, not projected)
slope_gcs <- terrain(elev_gcs, v="slope", neighbors=8, unit="degrees")
crs(slope_gcs, describe = T)

#save utm projection as well
slope_utm <- project(slope_gcs, utm_coord_ref)
crs(slope_utm, describe = T)

#crop with buffered hull to remove rows and columns to reduce raster extent
slope_crop_gcs <- crop(slope_gcs, buffer_gcs)

#simple plot to visually check alignment
plot(slope_crop_gcs)
plot(pts_gcs, add=T)

#check spatraster details
slope_crop_gcs #small resolution values ok because still in degrees

#get summary stats - will use a sample because dataset is large
#so wrap the summary function with values() to use ALL the values in the dataset
summary(values(slope_crop_gcs)) #save with snip 

#write raster to file
#set the GeoTIFF tag for NoDataValue to -9999, the National Ecological Observatory Network’s (NEON) standard NoDataValue
writeRaster(slope_crop_gcs, "outputs/raster_slope.tif", filetype="GTiff", overwrite=T, NAflag=-9999)

#plot cropped slope in ggplot
map_slope <- ggplot() +
  geom_spatraster(data = slope_crop_gcs) +
  #use color bar that is colorblind-friendly
  scale_fill_viridis_c(option = "magma", direction = -1) +
  theme(legend.position = c(0.20, 0.25),
        legend.title=element_text(size=7), legend.text=element_text(size=7)) +
  labs(fill = 'Slope (\u00B0)') +
  geom_spatvector(data = pts_gcs, size = 1.5, color ="black", fill = "black") + 
  geom_spatvector(data = buffer_gcs, fill=NA, color="black", lwd = 0.5) +
  # ggtitle("Slope in Lavinia study area")+
  coord_sf()

map_slope

#save plot in portrait layout
ggsave(filename="outputs/map_slope.pdf", 
       plot = map_slope, 
       device = cairo_pdf, 
       width = 100, 
       height = 145, 
       units = "mm")



# ---- VEGETATION COVARIATE ----

#read in the vegetation shapefile with vect()
veg <- vect("LIST_TASVEG_40_KING_ISLAND/list_tasveg_40_king_island.shp")

#check coordinate system
crs(veg, describe = T)#GDA94/MGAzone55:EPSG28355 (UTM projected)

#resave as veg_utm
veg_utm <- veg
crs(veg_utm, describe = T)

#save again in EPSG:4326 (gcs)
veg_gcs <- project(veg, gcs_coord_ref)
crs(veg_gcs, describe = T)

#tell R to forget the original object name
rm(veg)

#inspect attribute table
head(veg_gcs)

#get list of column names
names(veg_gcs) #we will use VEG_GROUP

#crop to remove rows and columns to reduce raster extent
veg_crop_gcs <- crop(veg_gcs, buffer_gcs)

#simple plot to visually check alignment
plot(veg_crop_gcs)
plot(pts_gcs, add=T)

#check how many factor levels will be used in veg map
unique(veg_crop_gcs$VEG_GROUP) #five levels

#shorten names
veg_crop_gcs$VEG_GROUP[veg_crop_gcs$VEG_GROUP == "Scrub, heathland and coastal complexes"] <- "Scrub / heath"
veg_crop_gcs$VEG_GROUP[veg_crop_gcs$VEG_GROUP == "Non eucalypt forest and woodland"] <- "Non-eucalypt"
veg_crop_gcs$VEG_GROUP[veg_crop_gcs$VEG_GROUP == "Modified land"] <- "Modified"     
veg_crop_gcs$VEG_GROUP[veg_crop_gcs$VEG_GROUP == "Other natural environments"] <- "Other natural"
veg_crop_gcs$VEG_GROUP[veg_crop_gcs$VEG_GROUP == "Saltmarsh and wetland"] <- "Saltmarsh / wetland"
                         
                         
#plot veg caterogies in ggplot2
map_veg <- ggplot() +
  geom_spatvector(data=veg_crop_gcs, aes(fill=factor(VEG_GROUP)))+
  scale_fill_manual(values=c("Modified" = "salmon1",
                             "Non-eucalypt" = "forestgreen",
                             "Other natural" = "aquamarine2",
                             "Saltmarsh / wetland" = "gold",
                             "Scrub / heath" = "darkolivegreen3"))+
  #"labs" gives a title to the legend
  labs(fill = 'Vegetation type')+
  geom_spatvector(data = pts_gcs, size = 1.5, color ="black", fill = "black") +
  theme(legend.position = c(0.22, 0.22),
        legend.title=element_text(size=7), legend.text=element_text(size=7)) +
  # ggtitle("Vegetation types in Lavinia study area")+
  coord_sf()

map_veg

#save plot in portrait layout
ggsave(filename="outputs/map_vegetation.pdf", 
       plot = map_veg, 
       device = cairo_pdf, 
       width = 100, 
       height = 145, 
       units = "mm")


# ---- DISTANCE TO NEAREST WATER COVARIATE ----

#read in the hydrology shapefile with vect()
water <- vect("LIST_HYDLINE_KING_ISLAND/list_hydline_king_island.shp")

#check coordinate system
crs(water, describe = T)#GDA94/MGAzone55:EPSG28355 (UTM projected)

#resave as water_utm
water_utm <- water
crs(water_utm, describe = T)

#save again in EPSG:4326 (gcs)
water_gcs <- project(water, gcs_coord_ref)
crs(water_gcs, describe = T)

#tell R to forget the original object name
rm(water)

#inspect attribute table
head(water_gcs)

#get list of column names
names(water_gcs) #we will use HYDLINE_ID: includes all types

#crop to remove rows and/or columns to reduce raster extent
water_crop_gcs <- crop(water_gcs, buffer_gcs)

#simple plot
plot(water_crop_gcs)
plot(pts_gcs, add=T)

#plot in ggplot2

unique(water_crop_gcs$HYDLNTY1)
water_crop_gcs$HYDLNTY1 <- as.factor(water_crop_gcs$HYDLNTY1)

map_water <- ggplot() +
  geom_spatvector(data=water_crop_gcs, (aes(color=factor(HYDLNTY1))),
                  lwd = 0.7) +
  scale_fill_manual(values=c("Artificial Watercourse" = "aquamarine2",
                             "Hydrographic Connector" = "lightblue2",
                             "Water Line" = "royalblue",
                             "Watercourse" = "blue")) +
  labs(color = "Water (course or stream)") +
  geom_spatvector(data = pts_gcs, size = 1.8, color ="purple3", fill = "purple3") + 
  geom_spatvector(data = buffer_gcs, fill=NA, color="black", lwd = 0.5) +
  # ggtitle("Water in Lavinia study area") +
  theme(legend.position = c(0.25, 0.22),
        legend.title=element_text(size=7), legend.text=element_text(size=7)) +
  coord_sf()

map_water

#save plot in portrait layout
ggsave(filename="outputs/map_water.pdf", 
       plot = map_water, 
       device = cairo_pdf, 
       width = 100, 
       height = 145, 
       units = "mm")

#calculate distance from camera points to nearest water feature
#first project water_crop_gcs to utm
water_crop_utm <- project(water_crop_gcs, utm_coord_ref)
crs(water_crop_utm, describe = TRUE)

#now calculate distances (not every pair, not to centre of water lines)
near_water_utm <- nearest(pts_utm, water_crop_utm, 
                          pairs=FALSE, centroids=FALSE, lines=FALSE, method="geo")

#inspect object
near_water_utm #36 rows -one for each camera point

#reproject to get lat/long values
near_water_gcs <- project(near_water_utm, gcs_coord_ref)

#store as data frame
near_water_gcs_df <- as.data.frame(near_water_gcs, geom="XY")


# ==============================================================================


# ---- COVARIATE EXTRACTION ----
#use utm projections for all layers to get measurements in metres where needed


# ---- EXTRACT ELEVATION + SLOPE AT CAMERA POINTS ----

#create stack from the SpatRaster layers
elev_crop_utm <- project(elev_crop_gcs, utm_coord_ref)
slope_crop_utm <- project(slope_crop_gcs, utm_coord_ref)
stack_rasters_utm <- c(elev_crop_utm, slope_crop_utm)

#inspect raster stack
stack_rasters_utm

#amend column names
names(stack_rasters_utm) <- c("elevation_m", "slope_degrees")
stack_rasters_utm

#extract values at camera points and store as dataframe
vals_rasters_utm <- terra::extract(stack_rasters_utm, pts_utm, df=T)

#inspect first 10 rows
head(vals_rasters_utm,10)

#merge output with pts_utm vector to get site names
vals_elev_slope_utm <- cbind(pts_utm, vals_rasters_utm[,-1])
head(vals_elev_slope_utm,10)

#save as dataframe and export to .csv
vals_elev_slope_df <- as.data.frame(vals_elev_slope_utm, geom="XY")


# ---- EXTRACT VEGETATION TYPE AT CAMERA POINTS


#reproject veg_crop_gcs in utm
veg_crop_utm <- project(veg_crop_gcs, utm_coord_ref)

#inspect
veg_crop_utm

#save new layer with only 'VEG_GROUP' factor
veg_group_utm <- veg_crop_utm[, c("VEG_GROUP")]

#simple plot
plot(veg_group_utm)
plot(pts_utm, add=T)

#extract veg group at camera points
vals_veg_utm <- terra::extract(veg_group_utm, pts_utm)

#inspect first 10 rows
head(vals_veg_utm,10)

#merge output with pts_utm vector to get site names
vals_veg_utm <- cbind(pts_utm, vals_veg_utm[,-1])
head(vals_veg_utm,10)

#save as dataframe
vals_veg_df <- as.data.frame(vals_veg_utm, geom="XY")


# ---- EXTRACT DISTANCE TO NEAREST WATER FOR EACH CAMERA POINT


#merge distance to nearest water output with pts_utm vector to get site names
near_water_utm <- cbind(pts_utm, near_water_utm[,-1])
head(near_water_utm,10)

#save new layer with only 'site' and distance' columns
vals_near_water_utm <- near_water_utm[, c("site", "distance")]

#rename columns
names(vals_near_water_utm) <- c("site", "water_m")
head(vals_near_water_utm)

#save as dataframe
vals_near_water_df <- as.data.frame(vals_near_water_utm, geom="XY")


# ---- MERGE ALL DATAFRAMES BY COMMON COLUMNS ----


#veg_vals_df column names don't match the other df column names
#so need to rename them first
names(vals_veg_df) <- c("site", "veg_group", "x", "y")

#then merge
vals_all <- merge(vals_elev_slope_df, vals_near_water_df) %>%
  merge(vals_veg_df)

head(vals_all)

#finally, merge with data to get lat/long columns
vals_final_lat_long <- merge(vals_all, data)

#export to .csv
write.csv(vals_final_lat_long, "outputs/site_covariates.csv", 
          fileEncoding = "ISO-8859-1", row.names=F)

# ==============================================================================



# ---- NEXT STEP: Go to "2_obs_level_covars"
