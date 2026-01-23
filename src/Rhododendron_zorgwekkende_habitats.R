#----------------------------------------------------------------------------
#-----------CASE STUDY INBO PART ON RHODODENDRON HABITAT PRIORITIZATION -----
#----------------------------------------------------------------------------

#------------------------
#----Load Packages-------
#------------------------
packages <- c("rgbif", "dplyr", "ggplot2", "rnaturalearth", "sf", "CoordinateCleaner", "stringr", "n2khab", "units")

for(i in packages) {
  print(i)
  if( ! i %in% rownames(installed.packages()) ) { install.packages( i ) }
  library(i, character.only = TRUE)
}


#-----------------------------------
#----Load Flanders ecoregions-------
#-----------------------------------
#Define spatial folder
spatial_folder<- file.path("data", "spatial")

#Load ecoregions
ecoregios<-st_read(file.path(spatial_folder, "ecoregio2002.shp"))

#Load Flanders shapefile
Flanders <- st_read(file.path(spatial_folder, "flanders.shp"))


#-----------------------------------
#----Load Natura2000 habitats------
#-----------------------------------
#Code largely based on the code written by Bram D'Hondt and Fleur Petersen for the RADIUS project (https://github.com/inbo/prius-radius)

# Gebruik gestandaardiseerde versie van de BWK/N2000 habitatkaart  waarin uitsluitend N2000 habitattypes en rbbs worden weergegeven (https://zenodo.org/records/3355193). 
hms <- read_habitatmap_stdized(file.path(spatial_folder, "habitatmap_stdized.gpkg"))
hms_pol <- hms$habitatmap_polygons 
hms_types <- hms$habitatmap_types

#Load habtitat types and subtypes
x <- hms_pol %>% 
  mutate(area = st_area(.)) %>% 
  inner_join(hms_types, by = "polygon_id") %>% 
  filter(grepl('^[0-9]', type)) %>%   #keep only n2000 habitattypes (not rbbs)
  filter(certain == TRUE) #Keep only types that are certain

n2khab <- hms_pol %>% 
  inner_join(hms_types, by = "polygon_id") %>% # hms_types en hms_pol samenvoegen 
  filter(certain == TRUE) %>%  # hms_types en hms_pol samenvoegen 
  filter(grepl('^[0-9]', type)) %>%   # Use only N2000 habitat types
  mutate(type = substr(type, 1, 4)) %>% # remove subtype codes
  filter(phab >= 50) %>% 
  group_by(type) %>%
  summarise(geom = sf::st_union(geom)) %>%
  mutate(area = as.numeric(st_area(.))) 

# naam van habitattypes toevoegen 
hab_names <- read_namelist(lang = "nl")  %>% 
  filter(grepl('^[0-9]', code)) 

n2khab <- n2khab %>% 
  left_join(read_namelist(lang = "nl"), by = c("type" = "code"))
x <- x%>% 
  left_join(read_namelist(lang = "nl"), by = c("type" = "code"))


#----------------------------------------------------------------------
#---Define N2000 habitat (sub)types and regionaal belangrijke biotopen
#----------------------------------------------------------------------
Rododendron_sensitive<-c("91F0",
                         "6430_bz",
                         "6430_hf",
                         "6430_hw",
                         "6430_mr",
                         "9110",
                         "9120",#Ook in Decleer
                         "9130",
                         "9150",
                         "9160",
                         "9190", #ook in Decleer
                         "91E0_vc",
                         "91E0_va",
                         "rbbhf",
                         "rbbmc",
                         "rbbmr",
                         "rbbms",
                         "rbbsm",
                         "rbbsg",
                         "rbbsp",
                         "rbbso",
                         "rbbsf",
                         "rbbppm")


keep<-"(91F0|6430_bz|6430_hf|6430_hw|6430_mr|9110|9120|9130|9150|9160|9190|91E0_vc|91E0_va|rbbhf|rbbmc|rbbmr|rbbms|rbbsm|rbbsg|rbbsp|rbbso|rbbsf|rbbppm)"

sensitive_all<-x %>%
  filter( grepl(keep, description_orig))
  
sensitive_N2000<-x%>%
  filter(type %in% c("91F0",
                     "6430_bz",
                     "6430_hf",
                     "6430_hw",
                     "6430_mr",
                     "9110",
                     "9120",#Ook in Decleer
                     "9130",
                     "9150",
                     "9160",
                     "9190", #ook in Decleer
                     "91E0_vc",
                     "91E0_va"))%>%
  st_union()
  
  
ecoregios<-st_transform(ecoregios, crs=st_crs(sensitive_N2000))

check<-st_intersection( ecoregios, sensitive_N2000)


#------------------------------------------------------
#-OPTIONAL: check where rododendron occurs in Flanders
#------------------------------------------------------

#------------------------------
#--Define download parameters--
#------------------------------
#Year Range (2015 - 2025): last 10 years
Min_year<-2015
Max_year<-2025

#Species (Rhododendron ponticum): 7327990 
taxon_key<-name_backbone(name = "Rhododendron ponticum")$usageKey 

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
Rhododendron_download<- occ_download(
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
occ_download_wait(Rhododendron_download)

#Retrieve downloaded records
rgbif::occ_download_get(Rhododendron_download, path = here::here("data", "interim"), overwrite = TRUE)
metadata <- rgbif::occ_download_meta(key = Rhododendron_download)
gbif_download_key <- metadata$key

#extract_GBIF_occurrence
data.path <- here::here("data","interim", gbif_download_key)
unzip(paste0(data.path,".zip"),exdir = data.path, overwrite = TRUE)
Rhododendron <- as.data.frame(data.table::fread(paste0(data.path,"/occurrence.txt"),
                                                        select=c("acceptedTaxonKey",
                                                                 "acceptedScientificName", 
                                                                 "decimalLatitude",
                                                                 "year",
                                                                 "decimalLongitude", 
                                                                 "coordinateUncertaintyInMeters",
                                                                 "identificationVerificationStatus", 
                                                                 "occurrenceID"),
                                                        header = TRUE))

#Retrieve citation of downloaded dataset
print(gbif_citation(occ_download_meta(Rhododendron_download))$download)


#----------------------------------------------------------
#-------------- Filter out records in Flanders ------------
#----------------------------------------------------------
#Convert records to sf dataframe
Rhododendron<- st_as_sf(Rhododendron, coords=c("decimalLongitude", "decimalLatitude"), crs=4326)%>%
  st_transform(crs=st_crs(Flanders))

#Select records in occurrence dataset that occur in polygon of Flanders
Rhododendron_flanders <- st_filter(Rhododendron, Flanders)


# Further filtering based on coodinateUncertaintyInMeters and identification status
Rhododendron_flanders<- Rhododendron_flanders%>%
  distinct(occurrenceID, .keep_all = TRUE) %>% # remove duplicates
  filter(is.na(coordinateUncertaintyInMeters) | 
         coordinateUncertaintyInMeters < 1000)%>%
  filter(!str_to_lower(identificationVerificationStatus) %in% identificationVerificationStatus_to_discard)


#--------------------------------------------
#--------- Plot records on a map-----------
#--------------------------------------------
#Convert to df
Rhododendron_plot <- Rhododendron_flanders %>%
  dplyr::mutate(Longitude = sf::st_coordinates(.)[,1],
                Latitude = sf::st_coordinates(.)[,2]) %>% 
  st_drop_geometry()


#Plot occurrence records on the map
ggplot() +
  geom_sf(data=Flanders, fill = "#f2f2f2")+
  geom_point(data = Rhododendron_plot, 
             aes(x = Longitude,
                 y = Latitude),
             shape = 22, 
             colour = "black", 
             size = 3,
             fill = "#f0b843ff") +
  labs(title= expression(paste(italic("Rhododendron ponticum")," (2015 - nu)")),
       x="", 
       y="") +
  theme_bw()   


