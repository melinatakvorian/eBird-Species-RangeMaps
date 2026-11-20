#CREATING NESTED LIST OF MATCHED SPECIES FROM EBIRD DATA

#SETUP----
##install packages----
# Package names
packages <- c("readxl","tidyverse","tidyr","dplyr","stringr","sf","terra","tmap", "leaflet", "ebirdst")

# Install packages not yet installed
installed_packages <- packages %in% rownames(installed.packages())
if (any(installed_packages == FALSE)) {
  install.packages(packages[!installed_packages])
}

# Packages loading
invisible(lapply(packages, library, character.only = TRUE))

#SET MAP TO PLANAR/FLAT TO PREVENT ISSUES AT THE ANTIMERIDIAN
sf_use_s2(FALSE)

# MATCH TEST OF SPECIES ----

#setup eBird connection
  # if (!requireNamespace("remotes", quietly = TRUE)) {
  #   install.packages("remotes")
  # }
  # remotes::install_github("ebird/ebirdst")

# ! set access key for data download - ONLY IF YOU HAVE NEVER BEFORE
  #    set_ebirdst_access_key("07ed6cdc-cdad-4e71-8f8f-e760d45dd193")

#use load_ranges() to get species ranges
species_names <- ebirdst_runs #ebirdst_runs has all the available species in it

#pull smartsheet list
cemml_raw <- read_xlsx("N:/RStor/CEMML/ClimateChange/0_Natural Resources Teams/Wildlife/_TEVAs/Species Assessments - Viewer.xlsx")

#trim CEMML master list dataset
# remove spaces in column names that we will keep because it is annoying to deal with in R
cemml_raw <- cemml_raw %>% rename(
  "Species.Common.Name" = `Species Common Name`,
  "Species.Latin.Name" = `Species Latin Name`,
  "Species.ID" = `Species ID#`
)

# remove the columns that are tallying each base up
cemml_raw <- cemml_raw %>% select(Species.Common.Name,Species.Latin.Name,Species.ID)

#MATCH TEST ----
#Matches the full name to the full name 
#i.e. matches 'Genus species subspecies' to 'Genus species subspecies'

##CEMML & eBird Match ----

### Matching scientific names -----
  #run match
  match_cemml_ebird_sci <- match(cemml_raw$Species.Latin.Name, species_names$scientific_name)
  
  #create list of matched names
  realmatch_sci <- character(length(match_cemml_ebird_sci))
  
  for(i in 1:length(match_cemml_ebird_sci)){
    val <- match_cemml_ebird_sci[i]
    realmatch_sci[i] <- species_names$common_name[val]
  }
  
  realmatch_sci <- realmatch_sci[!is.na(realmatch_sci)]
  
#### Matching common names -----
  #run match
  match_cemml_ebird_com <- match(cemml_raw$Species.Common.Name, species_names$common_name)
  
  #create list of matched names
  realmatch_com <- character(length(match_cemml_ebird_com))
  
  for(i in 1:length(match_cemml_ebird_com)){
    val_com <- match_cemml_ebird_com[i]
    realmatch_com[i] <- species_names$common_name[val_com]
  }
  
  realmatch_com <- realmatch_com[!is.na(realmatch_com)]
  
#### Check for differences in the matched lists ----
  if(!(length(realmatch_sci) == length(realmatch_com))){
    print("There is a difference in the matches detected in these datasets")
  }
  
  if(length(realmatch_sci) > length(realmatch_com)){
    print("There are more matches detected using scientific names than were detected using common names") 
  }else if(length(realmatch_sci) < length(realmatch_com)){
    print("There are more matches detected using common names than were detected using scientific names")
  }
  
  #VIEW THE DIFFERENCES BETWEEN THE SCIENTIFIC-NAME-BASED MATCHES AND THE COMMON-NAME-BASED MATCHES
  missing_from_sci_matches <- setdiff(realmatch_com, realmatch_sci)
  missing_from_sci_matches #print the names of species that exist in eBird, but are currently not being matched with our CEMML list
  
#### Correct species scientific name (LOCALLY) to create most matches possible ----
  #here is example code to run to correct the name of a species within the cemml_raw object
    #identify the row number of this species and insert it in the brackets
  
    # cemml_raw$Species.Scientific.Name[row number] <- "[New species name]" 
  
  ### RE-Matching scientific names -----
    #run match
    match_cemml_ebird <- match(cemml_raw$Species.Latin.Name, species_names$scientific_name)

    #create list of matched names
    realmatch <- character(length(match_cemml_ebird))

    for(i in 1:length(match_cemml_ebird)){
      val <- match_cemml_ebird[i]
      realmatch[i] <- species_names$scientific_name[val]
    }

    realmatch <- realmatch[!is.na(realmatch)]
    
    #PULL INDIVIDUAL SPECIES Data ----
    ## identify species we don't already have maps for ----
    completed_range_maps <- read_xlsx("N:/RStor/CEMML/ClimateChange/0_Natural Resources Teams/Wildlife/_TEVAs/_RangeMaps/T&E Range Map Data.xlsx")
    completed_range_maps <- completed_range_maps %>% select(c('Species Common Name', 'Species Latin Name', 'Species ID'))
    
    #create list of matched names based on full scientific name
    #THIS LOGIC MAY NEED IMPROVEMENT
    needed_range_maps <- realmatch[!realmatch %in% completed_range_maps$`Species Latin Name`]

    rangefile <- as.list(needed_range_maps) #the list of species that eBird has that we need!
    tester <- rangefile #create a copy, in case

    ##VIEW THE DIFFERENCES BETWEEN THE SCIENTIFIC-NAME-BASED MATCHES AND THE COMMON-NAME-BASED MATCHES
    #missing_from_sci_matches2 <- setdiff(needed_range_maps_com, needed_range_maps)
    #missing_from_sci_matches2 #print the names of species that exist in eBird, but are currently not being matched with our CEMML list

#Append geospatial file to species in nested list ----

for(i in 1:length(rangefile)){
  species <- needed_range_maps[i]
  
  ebirdst::ebirdst_download_status(species,
                          path = ebirdst_data_dir(),
                          download_ranges = TRUE,
                          pattern = "_27km_",
                          force = FALSE)
  
  df_to_append <- load_ranges(
    species,
    resolution = "27km",
    smoothed = TRUE,
    path = ebirdst_data_dir()
  )
  
  rangefile[[i]]$data <- df_to_append
  
  ##add speciesID to datasets----
  speciesID <- which(cemml_raw$Species.Latin.Name == species)
  speciesID <- as.numeric(speciesID)
  
  rangefile[[i]][[2]]$speciesID <- cemml_raw$Species.ID[speciesID]
  
  print(paste(species, "speciesID: ",speciesID, " | has been added"))
  #a line after this will say whether or not the species file already existed
  
  #message showing all species that were added after this was run
  if(i == length(rangefile)){
    print(paste("the following species' geometries were added: ", needed_range_maps))
  }
  
}

##merging breeding migration layers----
testlist <- rangefile
list <- c()
for(i in 1:length(testlist)){
  if(length(testlist[[i]][[2]]$season) > 3){
    df <- testlist[[i]][[2]]
    
    merged_geom1 <- sf::st_union(df[c(3,4),]) 
    merged_geom <- sf::st_make_valid(merged_geom1) #validate geometry
    
    # Take attributes from row 3 (or customize later)
    merged_row1 <- df[3,]
    sf::st_geometry(merged_row1) <- merged_geom1
    
    # Combine merged row with rows 1 and 2
    testlist[[i]][[2]] <- rbind(
      df[c(1,2),],  # keep rows 1 and 2
      merged_row1            # add merged polygon
    )
    
    testlist[[i]][[2]]$season[3] <- "migration"
    #testlist[[i]][[2]]$drawOrder[3] <- 1
    testlist[[i]][[2]] <- st_make_valid(testlist[[i]][[2]])  # <-- validate the whole object
    
    print(paste(testlist[[i]][[2]]$scientific_name[1], " merged 2 rows | index number: ", i))
  }
  else if(length(testlist[[i]][[2]]$season) == 3){ #label the third one as just 'migration' 
    testlist[[i]][[2]]$season[3] <- "migration"
    print(paste(testlist[[i]][[2]]$scientific_name[1], " relabled row | index number: ", i))
  }
  else if(length(testlist[[i]][[2]]$season) < 3){ #print a message to check that nothing else was missed
    print(paste("SEE HERE: ", testlist[[i]][[2]]$scientific_name[1], " has less than 3 rows: ",
                testlist[[i]][[2]]$season[1], " ", testlist[[i]][[2]]$season[2],
                " | index number: ", i))
    
    list[length(list)+1] <- testlist[[i]][[2]]$scientific_name[1] #create a list of the species that do not have migratory ranges
    list[length(list)+1] <- i
    
  }
  
  #print all of the species that do not have migratory ranges
  if(i == length(testlist)){
    print("THESE SPECIES WERE NOT CHANGED BECAUSE THEY DO NOT HAVE MIGRATORY RANGES: ")
    print(list)
  }
}

#Add drawing order column----
  #we want the following drawing order: 
    #     season == "migration"            ~ 1,
    #     season == "nonbreeding"          ~ 2,
    #     season == "breeding"             ~ 3,
    #     season == "resident"             ~ 1,
    #     season == "general distribution" ~ 1,
    #     TRUE                             ~ 1

  for(i in 1:length(testlist)){
    bird <- testlist[[i]][[2]]
        bird <- bird %>% 
          mutate(drawOrder = case_when(
            season == "migration"            ~ 1,
            season == "nonbreeding"          ~ 2,
            season == "breeding"             ~ 3,
            season == "resident"             ~ 1,
            TRUE                             ~ 1
          )
          )
        
    testlist[[i]][[2]] <- bird
}


#exporting SHAPEfiles to folder ----

#store folder path
  shapefile_folder <- "N:/RStor/CEMML/ClimateChange/0_Natural Resources Teams/Wildlife/_TEVAs/_RangeMaps/Shapefiles/Temporary"

#identify files that are already completed
  speciesdone <- list.files(path = shapefile_folder, pattern = "\\.shp$")

#remove .shp ending to be able to run comparison later
  for(i in 1:length(speciesdone)){
    strL <- str_length(speciesdone[i])
    newL <- strL - 4
    speciesdone[i] <- str_sub(speciesdone[i],1,newL)
  }

#EXPORT ALL FILES IN LIST THAT HAVE NOT BEEN DONE ALREADY
#list <- c()
  #create empty df for tracking species that we add to our database
  extracted_list <- c()
  
  for(i in 1:length(testlist)){
  
  #pull list item out so that it can be saved individually
  species_object <- testlist[[i]][[2]]
  
  ##rename columns to be <10 characters long----
  species_object <- rename(species_object,
                           spec_code = species_code,
                           sci_name = scientific_name, 
                           comm_name = common_name,
                           predic_yr = prediction_year,
                           start_dt = start_date,
                           end_dt = end_date)
  
  #Column name key below:
  #species_code -> spec_code
  #scientific_name -> sci_name
  #common_name -> comm_name
  #prediction_year -> predict_yr
  #type (not changed)
  #season (not changed)
  #start_date (not changed)
  #end_date (not changed)
  #geom (not changed)
  #speciesID (not changed)
  
  ##pull species common name ----
  
  #use common name
  name <- species_object$comm_name[1] #pull common name
  name <- gsub(" ", "", tools::toTitleCase(name)) #take out space, use TitleCase
  name <- gsub("'", "", name) #remove apostrophes, ArcGIS Pro does not like them
  
  #CHECK TO SEE IF ALREADY COMPLETED -> IF NOT, create unique name for file
  if(name %in% speciesdone) next #SKIP THIS SPECIES BECAUSE IT IS ALREADY DONE
  
  # #create name using name
  shapefile_location <- paste0(shapefile_folder,"/", name, ".shp")

  #export shapefile to file path
  st_write(species_object, shapefile_location, append=FALSE)
  
  #adding this species to the list that we will save locally
  extracted_list[length(extracted_list)+1] <- c(species_object$comm_name)
  extracted_list[length(extracted_list)+1] <- c(species_object$sci_name)
  
  }

#SAVE PROGRESS OF SPECIES----
  if(is.null(extracted_list)){
    print("NOTHING WAS PRODUCED FROM THIS RUN. NO EXTRACTED LIST WILL BE SAVED AT THIS TIME")
  }else{
    #create list of MATCHED
    eBird_extracted_matches <- as.data.frame(matrix(extracted_list, ncol = 2, byrow = TRUE))
    colnames(eBird_extracted_matches) <- c("Latin.Name", "Common.Name")
    
    ##write to Output folder ----
    current_date <- format(Sys.Date(), "%Y%m%d")  # e.g., "20250924"
    
    write.csv(eBird_matches, paste0(getwd(), "/extracted_eBird_matches", current_date, ".csv"))
  }
  
  
#Visualize range maps (not necessary)----

  # #before geometry is merged
  # ceruleanwarbler <- as.data.frame(rangefile[38]) %>% 
  #   sf::st_as_sf()
  # #after geometry is merged (this is to check that there are no issues around the poles)
  # ceruleanwarbler <- as.data.frame(testlist[38]) %>% 
  #   sf::st_as_sf()
  # 
  # 
  # tmap_mode("view")
  # tm_shape(World, bbox = st_bbox(ceruleanwarbler)) +
  #   tm_polygons(fill = "gray90", col = "white") +  # background map
  #   
  #   tm_shape(ceruleanwarbler) +
  #   tm_borders(col = "blue", lwd = 2) +
  #   tm_fill(col = "blue", alpha = 0.3) 
  # 
  # species_rows$geometry <- st_simplify(species_rows$geometry, dTolerance = 0.01)

  