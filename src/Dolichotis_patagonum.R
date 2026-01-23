#----------------------------------------------------------------------------
#-----------CASE STUDY INBO PART ON DOLICHOTIS PATAGONUM ------------
#----------------------------------------------------------------------------

#------------------------
#----Load Packages-------
#------------------------
packages <- c("rgbif", "dplyr", "ggplot2", "rnaturalearth", "sf", "CoordinateCleaner", "stringr")

for(i in packages) {
  print(i)
  if( ! i %in% rownames(installed.packages()) ) { install.packages( i ) }
  library(i, character.only = TRUE)
}


#----------------------------------------------------------
#-------------- Load shape of Flanders -------------------
#----------------------------------------------------------
#Create folder for storing Flanders shapefile
spatial_folder<- file.path("data", "spatial")
dir.create(spatial_folder)

#Upload the spatial of Flanders (shapefile retrieved from https://zenodo.org/records/3386224))
zen4R::download_zenodo(doi="https://doi.org/10.5281/zenodo.3386224", 
                       path=spatial_folder,
                       files=c("flanders.shp",
                               "flanders.dbf",
                               "flanders.prj",
                               "flanders.shx"),
                       timeout=100,
                       quiet=FALSE)

Flanders <- read_sf(file.path(spatial_folder, "flanders.shp"))


#------------------------------
#--Define download parameters--
#------------------------------
#Year Range (1950 - 2026)
Min_year<-1950
Max_year<-2026

#Species (Dolichotis patagonum)
taxon_key<-name_backbone(name = "Dolichotis patagonum")$usageKey 

#All basis of record types, except `FOSSIL SPECIMEN` and `LIVING SPECIMEN`, which can have misleading location information (e.g. location of captive animal).
basis_of_record <- c(
  "OBSERVATION", 
  "HUMAN_OBSERVATION",
  "MATERIAL_SAMPLE",
  "PRESERVED_SPECIMEN", 
  "UNKNOWN", 
  "MACHINE_OBSERVATION",
  "OCCURRENCE"
)

#Not a download parameter but a filter afterwards
identificationVerificationStatus_to_discard <- c( "unverified",
                                                  "unvalidated",
                                                  "not validated",
                                                  "under validation",
                                                  "not able to validate",
                                                  "control could not be conclusive due to insufficient knowledge",
                                                  "1",
                                                  "uncertain",
                                                  "unconfirmed",
                                                  "douteux",
                                                  "invalide",
                                                  "non r\u00E9alisable",
                                                  "verification needed" ,
                                                  "unconfirmed - not reviewed",
                                                  "validation requested")

#------------------------------------
#---Download occurrence records----
#------------------------------------
#--------------------------------------------
gbif_user  <- Sys.getenv("GBIF_USER",   unset = NA)
gbif_pwd   <- Sys.getenv("GBIF_PWD",    unset = NA)
gbif_email <- Sys.getenv("GBIF_EMAIL",  unset = NA)

#Download records from GBIF server
Dolichotis_patagonum_download<- occ_download(
  pred("taxonKey", taxon_key),   #Retrieve all Dolichotis patagonum records
  pred_in("basisOfRecord", basis_of_record), #Only predefined basis of records
  pred_gte("year", Min_year), #earliest year 
  pred_lte("year", Max_year), #latest year
  pred("hasGeospatialIssue", FALSE), #Remove default geospatial issues
  pred("hasCoordinate", TRUE), # Keep only records with coordinates
  pred("occurrenceStatus", "PRESENT"), #Keep only presences
  user  =  gbif_user,
  pwd   = gbif_pwd,
  email = gbif_email,
  curlopts = list(http_version = 2)
)

#Follow the status of the download    
occ_download_wait(Dolichotis_patagonum_download)

Dolichotis_patagonum_download<-"0005177-260120142942310"
#Retrieve downloaded records
rgbif::occ_download_get(Dolichotis_patagonum_download, path = here::here("data"), overwrite = TRUE)
metadata <- rgbif::occ_download_meta(key = Dolichotis_patagonum_download)
gbif_download_key <- metadata$key

#extract_GBIF_occurrence
data.path <- here::here("data", gbif_download_key)
unzip(paste0(data.path,".zip"),exdir = data.path, overwrite = TRUE)
Dolichotis_patagonum <- as.data.frame(data.table::fread(paste0(data.path,"/occurrence.txt"),
                                          select=c("acceptedTaxonKey",
                                                   "acceptedScientificName", 
                                                   "decimalLatitude",
                                                   "year",
                                                   "decimalLongitude", 
                                                   "coordinateUncertaintyInMeters",
                                                   "identificationVerificationStatus"),
                                          header = TRUE))

#Retrieve citation of downloaded dataset
print(gbif_citation(occ_download_meta(Dolichotis_patagonum_download))$download)



#----------------------------------------------------------
#-------------- Filter out records in Flanders ------------
#----------------------------------------------------------
#Convert records to sf dataframe with the same CRS as the Flanders shapefile
Dolichotis_patagonum <- st_as_sf(Dolichotis_patagonum, coords=c("decimalLongitude", "decimalLatitude"), crs=4326)%>%
  st_transform(crs=st_crs(Flanders))

#Select records that occur in polygon of Flanders
Dolichotis_patagonum_flanders<- st_filter(Dolichotis_patagonum, Flanders)


# Create a new column with lat and lon based on the geometry column, remove the latter
Dolichotis_patagonum_flanders <- Dolichotis_patagonum_flanders %>%
  dplyr::mutate(Longitude = sf::st_coordinates(.)[,1],
                Latitude = sf::st_coordinates(.)[,2]) %>% 
  st_drop_geometry()



#------------------------------------
#Further data cleaning
#------------------------------------
#Remove coordinates with a higher uncertainty than 10km as well as those that are not validated.
Dolichotis_patagonum_cleaned <- Dolichotis_patagonum_flanders %>%
  filter(is.na(coordinateUncertaintyInMeters) | 
           coordinateUncertaintyInMeters < 10000)%>%
  filter(!str_to_lower(identificationVerificationStatus) %in% identificationVerificationStatus_to_discard)

print(paste0(nrow(Dolichotis_patagonum_flanders)-nrow(Dolichotis_patagonum_cleaned), " records deleted; ",
             nrow(Dolichotis_patagonum_cleaned), " records remaining." )) 


#--------------------------------------------
#--------- Plot records on a map-----------
#--------------------------------------------

#Plot occurrence records on the map
ggplot() +
  geom_sf(data=Flanders, fill = "#f2f2f2")+
  geom_point(data = Dolichotis_patagonum_cleaned, 
             aes(x = Longitude,
                 y = Latitude),
             shape = 22, 
             colour = "black", 
             size = 3,
             fill = "#f0b843ff") +
  labs(title= expression(paste(italic("Dolichotis patagonum")," (1950 - nu)")),
       x="",
       y="") +
  theme_bw()              


#-----------------------------------------------------------------
#--Identify cells with occs in consecutive years----------
#-----------------------------------------------------------------

#Load UTM10 layer
utm10<-sf::st_read(file.path(spatial_folder, "be_10km.shp" ))%>%
  st_transform(crs=st_crs(Flanders))

#Convert occurrences to sf dataframe
Dolichotis_patagonum_cleaned<-st_as_sf(Dolichotis_patagonum_cleaned, coords=c("Longitude", "Latitude"), crs=st_crs(Flanders))

#Add cellcodes to occurrences
DP_utm10<- Dolichotis_patagonum_cleaned%>%
  st_intersection(utm10)%>%
  select(c(acceptedScientificName,year, CELLCODE, geometry))

#Get cells with consecutive observations
consecutive_records <- DP_utm10%>%
  arrange(CELLCODE, year) %>%
  group_by(CELLCODE)%>%
  mutate(year = as.integer(year),
         consecutive_record = year %in% (year+1))%>%
  filter(consecutive_record==TRUE)%>%
  pull(CELLCODE)%>%
  unique()


#-----------------------------------------------------------------
#---------Plot occurrences in consecutive years in 10 x 10km cells -----------
#-----------------------------------------------------------------
Dolichotis_patagonum_consecutive<-DP_utm10%>%
  filter(CELLCODE %in% consecutive_records)%>%
  dplyr::mutate(Longitude = sf::st_coordinates(.)[,1],
                Latitude = sf::st_coordinates(.)[,2]) %>% 
  st_drop_geometry()

utm10_consecutive <-utm10%>%
  filter(CELLCODE %in% consecutive_records)
  
ggplot() +
  geom_sf(data=Flanders, fill = "#f2f2f2")+ 
  geom_sf(data = utm10_consecutive, color="red") +
  geom_point(data = Dolichotis_patagonum_consecutive,
             aes(x = Longitude,
                 y = Latitude),
             shape = 22, 
             colour = "black", 
             size = 1,
             fill = "#f0b843ff") +
  #labs(title= expression(paste("10 x 10 km cells with consecutive observations of ",italic("Dolichotis patagonum")," (1950 - nu)")))+
  labs(x="",
       y="") +
  theme_bw()   
