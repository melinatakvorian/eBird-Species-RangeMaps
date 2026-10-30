#Author: Melina Takvorian, melina.takvorian@colostate.edu
#Last edited: 10/20/2025

#DESCRIPTION: 
#This R Script connects the user to the eBird status and trends dataset, allowing them to pull specific species range data. 
#It requires that you have an access key, with permission granted from eBird. 

#SETUP----
##set working directory to pull the files----
setwd("N:/RStor/CEMML/ClimateChange/0_Natural Resources Teams/Wildlife/_RangeMaps/eBird-Species-RangeMaps")

##install packages----
# Package names
packages <- c("tidyverse","tidyr","dplyr","sf","terra","tmap", "leaflet", "ebirdst")

# Install packages not yet installed
installed_packages <- packages %in% rownames(installed.packages())
if (any(installed_packages == FALSE)) {
  install.packages(packages[!installed_packages])
}

# Packages loading
invisible(lapply(packages, library, character.only = TRUE))

#importing eBird data through R ----

if (!requireNamespace("remotes", quietly = TRUE)) {
  install.packages("remotes")
}
remotes::install_github("ebird/ebirdst")


#----------------------------------------------------------------------  
  #SET ACCESS KEY FOR DATA DOWNLOAD
  #NEED TO REQUEST ACCESS FROM EBIRD? Go here: (https://science.ebird.org/en/status-and-trends/download-data)
  set_ebirdst_access_key("k26qd60hsqu7") 
#-------------------------------------------------------------------
  

