

#### SPECIES DATA PROCESSING ####

# The following script processes our different forms of data based on rules for different datasets, so that
# they are ready for use in our integrated SDMs.

library(dplyr)
library(stringr)
library(sf)
#library(rgdal)
library(terra)
library(qs2)

# Import local functions
sapply(list.files("functions", full.names = TRUE, pattern = "\\.R$"), source)

###----------------------###
### 0. Bash preparation ####
###----------------------###

args <- commandArgs(TRUE)

# THis should only run if the script is being run from the command line
if (length(args) != 0) {
  # Set arguments
  dateAccessed <- args[1]
  # Set the working directory
  setwd("~/BioDivMapping")
}

###-----------------###
### 1. Preparation ####
###-----------------###

# if it is not already, define dateAccessed
if (!exists("dateAccessed")) {
  stop("Please define a run date for the model first.")
}

# define repo folder names
folderName <- paste0("data/run_", dateAccessed)
tempFolderName <- paste0(folderName, "/temp")

# import project control parameters into the environment
readRDS(paste0(folderName,"/controlPars.RDS")) %>% 
  list2env(envir = .GlobalEnv)

# import regionGeometry list
if(file.exists(paste0(folderName, "/regionGeometry.RDS"))){
  regionGeometry <- readRDS(paste0(folderName, "/regionGeometry.RDS"))
} else {
  stop("Please source defineRegionGeometry.R first.")
}

# Import datasets
speciesData <- read_sf(file.path(extFolderName, "speciesDataImported.gpkg")) |>
  rename(geometry = geom)

# Import taxa list and data types for processing
focalTaxon <- read.csv(paste0(folderName, "/focalTaxa.csv"), header = T)
focalTaxon <- focalTaxon[focalTaxon$include,]

# import polyphyletic groups
if(file.exists(paste0(folderName, "/polyphyleticSpecies.csv"))){
  polyphyleticSpecies <- read.csv(paste0(folderName, "/polyphyleticSpecies.csv"), header = T)
} 

# Import subgroup list
subGroupDF <- read.csv(paste0(folderName, "/subGroups.csv"))

# import baseRaster
baseRaster <- rast(file.path(folderName, "baseRaster.tiff"))

###------------------------------###
### 3. Preparing for processing ####
###------------------------------###

# Import metadata summary
if (file.exists(paste0(folderName, "/metadataSummary.csv"))) {
  dataTypes <- read.csv(paste0(folderName, "/metadataSummary.csv"))
  speciesData$processing <- dataTypes$processing[match(speciesData$datasetKey, dataTypes$datasetKey)]
} else {
  speciesData$processing <- "presenceOnly"  
}
speciesData <- speciesData[!is.na(speciesData$processing),]

# datasets and narrow down to focal region 
# & split into list of datasets
projcrs <- "+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0"
speciesData2 <- lapply(unique(speciesData$name), FUN  = function(x) {
  GBIFItem <- speciesData[speciesData$name == x,]
  GBIFcropped <- st_intersection(GBIFItem, st_transform(regionGeometry, crs = projcrs))
  GBIFcropped
})
names(speciesData2) <- unique(speciesData$name)

###----------------###
### 2. Processing ####
###----------------###

# Loop through and apply different processing scripts to various data types based on rules
# For now we only have three rules
# 1. Is there a pre-set script for its processing?
# 2. Is it presence/absence?
# 3. Is it presence only?

# Start a processed data list
processedData <- list()
namesProcessedData <- c()
for (ds in seq_along(speciesData2)) {
  focalData <- speciesData2[[ds]]
  
  # Remove invalid months if we have bird data
  if ("birds" %in% focalData$taxa) {
    focalData <- focalData[!(focalData$taxa == "birds" & focalData$month %in% c(1,2,3,4,9,10,11,12,NA,"")),]
  }
  
  # If the dataset is empty, skip it
  if (nrow(focalData) == 0) next
  
  dataType <- unique(focalData$processing)
  datasetName <- names(speciesData2)[ds]
  newDataset <- NULL
  
  cat("Currently processing dataset '", datasetName,"' \n", sep = "")
  
  source("pipeline/integration/utils/defineProcessing.R")
  if (is.null(newDataset)) {
    processedData[[ds]] <- NA
    namesProcessedData[ds] <- datasetName
    next
  }
  
  # add simpleScientificName column
  if ("acceptedScientificName" %in% colnames(newDataset)) {
    newDataset <- newDataset %>%
      mutate(
        simpleScientificName =  str_extract(acceptedScientificName, "^[A-Za-z]+\\s+[a-z]+") ,
        # Replace space with underscore in simpleScientificName
        simpleScientificName = gsub("-", "", gsub("×","", gsub(" ", "_", simpleScientificName)))
      )} else {
        newDataset <- newDataset %>%
          mutate(simpleScientificName = gsub("-", "", gsub("×","", gsub(" ", "_", scientificName))))
      }
  
  # Add in polyphyletic taxa
  if(file.exists(paste0(folderName, "/polyphyleticSpecies.csv"))){
    newDataset$taxa <- ifelse(newDataset$acceptedScientificName %in% polyphyleticSpecies$acceptedScientificName, 
                              polyphyleticSpecies$taxa[match(newDataset$acceptedScientificName, polyphyleticSpecies$acceptedScientificName)], 
                              newDataset$taxa)
  } 
  
  # convert year to numeric
  newDataset$year <- as.numeric(newDataset$year)
  
  # Save and name new dataset
  processedData[[ds]] <- newDataset
  namesProcessedData[ds] <- datasetName
}

names(processedData) <- namesProcessedData

# Remove empty datasets
processedData <- processedData[!(unlist(lapply(processedData,is.null)))]
processedData <- processedData[!(unlist(lapply(processedData,FUN = function(x) {is.null(nrow(x))})))]
processedData <- processedData[unlist(lapply(processedData,nrow)) > 0]
# update namesProcessedData
namesProcessedData <- names(processedData)

###-------------------------###
### 2a. Add sensitive data ####
###-------------------------###

# Check which datasets are relevant
sensitiveNames <- read.csv("data/sensitive/sensitiveDatasets.csv")
relevantSensitiveData <- unique(sensitiveNames$dataset[sensitiveNames$taxa %in% focalTaxon$taxa])
if (length(relevantSensitiveData) > 0) {
  for (sensData in relevantSensitiveData) {
    sensDataset <- readRDS(paste0("data/sensitive/", sensData, ".RDS" ))
    sensDataset <- st_transform(sensDataset, crs)
    sf_use_s2(FALSE)
    sensDataset <- sensDataset %>%
      st_filter(regionGeometry, .predicate = st_within)
    sf_use_s2(TRUE) 
    sensDataset <- sensDataset[sensDataset$taxa %in% unique(focalTaxon$taxa),c("acceptedScientificName", "individualCount", "dataType", "taxa", "year",
                                                                               "taxonKeyProject", "threatenedListStatus", "simpleScientificName", "datasetName")]
    sensDatasetObf <- snapToBaseRaster(sensDataset, baseRaster)
    processedData[[sensData]] <- sensDatasetObf
  }}

# Remove non-TOV birds if necessary
if ("birds" %in% focalTaxon$taxa) {
  birdSpecies <- unique(processedData[["TOVData"]]$acceptedScientificName)
  processedData <- lapply(processedData, FUN = function(x) {
    x <- x[!(x$taxa %in% "birds" & !(x$acceptedScientificName %in% birdSpecies)),]
  })
}
  
###------------------------------------###
### 3. Remove alien species from data ####
###------------------------------------###

alienSpeciesList <- readRDS("data/external/alienSpeciesList.RDS")
processedDataNative <- lapply(1:length(processedData), FUN = function(ds) {
  focalDataset <- processedData[[ds]]
  startingRows <- nrow(focalDataset)
  noAliens <- focalDataset[!(focalDataset$simpleScientificName %in% alienSpeciesList$simpleScientificName),]
  cat("Removed",startingRows - nrow(noAliens),"observations of alien species from", names(processedData)[ds],"\n")
  noAliens
})
names(processedDataNative) <- names(processedData)

###-------------------------###
### 4. Mask lake/city data ####
###-------------------------###

# Import mask for removing species data in cities and lakes

if (maskCityData) {
  if (!file.exists("localArchive/mask100.tiff")) {
    maskedCats <-  c("Airports", "Continuous urban fabric", "Discontinuous urban fabric", "Industrial or commercial units",
                     "Green urban areas", "Sport and leisure facilities", "Glaciers and perpetual snow")
    cityMask <- produceLandscapeMask("data/temp/CORINE/EEA.zip", maskedCats, baseRaster, crs, res)
    # save mask
    make_path("localArchive") # ensure path exists
    writeRaster(cityMask, "localArchive/mask100.tiff", overwrite = TRUE)
  } else {
    cityMask <- rast("localArchive/mask100.tiff")
  }
  cityMaskNA <- st_transform(st_as_sf(as.polygons(ifel(cityMask == 1, 1, NA))), crs= "+proj=longlat +ellps=WGS84")
  
  maskedData <- lapply(processedDataNative, FUN = function(x) {
    newDatasetLongLat <- st_transform(x, crs = "+proj=longlat +ellps=WGS84")
    newDatasetMasked <- st_intersection(newDatasetLongLat, cityMaskNA)
    cat("\nDataset masked.", (nrow(x) - nrow(newDatasetMasked)), "entries removed.")
    newDatasetMasked2 <- st_transform(newDatasetMasked, crs = crs)
    return(newDatasetMasked2)
  })
} else {
  maskedData <- processedDataNative
}

maskedData <- maskedData[lapply(maskedData,nrow)>0]

###----------------------------------------------------------###
### 5. Remove species with less than requisite observations ####
###----------------------------------------------------------###

countedData <- do.call(rbind, lapply(maskedData, FUN = function(x) {
  if ("individualCount" %in% colnames(x)) {
    ds <- st_drop_geometry(x[x$individualCount > 0, "simpleScientificName"])
  } else {ds <- st_drop_geometry(x[,"simpleScientificName"])}
  ds
})) %>% group_by(simpleScientificName) %>% tally()

# Identify species to keep
speciesToKeep <- countedData[countedData$n > speciesOccurrenceThreshold,"simpleScientificName"]
# drop species not meant to be included (not defined in focalTaxa when level == "species")
## only executed if all imported taxa are level = "species"
if (all(focalTaxon$level == "species")) {
  speciesToKeep <- speciesToKeep[speciesToKeep$simpleScientificName %in% focalTaxon$scientificName,]
} else {
  ## not sure how to check if only appropriate species downloaded when 
  ## higher order taxa were defined in focalTaxa.csv
}
nSpeciesRemoved <- nrow(countedData) - nrow(speciesToKeep)
cat("\nRemoving", nSpeciesRemoved,"species with too few notifications")
countedData2 <- lapply(maskedData, FUN = function(x2) {
  ds <- x2[x2$simpleScientificName %in% speciesToKeep$simpleScientificName,]
  ds
})
countedData2 <- countedData2[lapply(countedData2,nrow)>0]

# filter only species associated with focalTaxon
countedData2_foo <- purrr::map(countedData2, ~{
  for (focalTaxonName in unique(focalTaxon$taxa)) {
    # Extract the level and associated species for the current taxa
    taxon_info <- filter(focalTaxon, taxa == focalTaxonName)
    # If level is "species", filter to include only the relevant species for this taxa
    if(any(taxon_info$level == "species")){
      if(all(taxon_info$level == "species")){
        .x <- filter(.x, simpleScientificName %in% taxon_info$scientificName)
      } else {
        browser()
        message("speciesDataProcessing.R: not sure how to filter species when some taxa are specified at different taxonomic level.")
      }
    }
  }
  return(.x)
})


###----------------------------------------------------------###
### 6. Clustering of datta ####
###----------------------------------------------------------###

if (clustering == TRUE) {
  cat("\nBeginning species clustering")
  clusteredResults <- clusterSpeciesData(focalTaxon, countedData2, baseRaster, 40)
  countedData2 <- clusteredResults$speciesData
  focalTaxon <- clusteredResults$focalTaxon
  write.csv(focalTaxon, paste0(folderName, "/focalTaxa.csv"), row.names = F)
}

# Remove any species with NA in their name before saving and then once again get rid of empty datasets
countedData2 <- lapply(countedData2, FUN = function(ds) {
  ds[!is.na(ds$simpleScientificName),]
})
countedData2 <- countedData2[lapply(countedData2,nrow)>0]


qs_save(countedData2, paste0(folderName, "/speciesDataProcessed.qs"))
#saveRDS(maskedData, paste0(folderName, "/speciesDataProcessed.RDS"))


###--------------------------------###
### 6. Compile into one data.frame ####
###--------------------------------###

# Edit data frames to have the same number of columns
processedDataCompiled <- do.call(rbind, lapply(1:length(countedData2), FUN = function(x) {
  dataset <- countedData2[[x]]
  datasetName <- names(countedData2)[x]
  datasetType <- unique(dataset$dataType)
  if (!("individualCount" %in% colnames(dataset))) {
    dataset$individualCount <- 1
  }
  datasetShort <- dataset[, c("acceptedScientificName", "individualCount", "geometry", "taxa", "year", "dataType", 
                              "taxonKeyProject", "simpleScientificName", "threatenedListStatus")]
  datasetShort$dsName <- datasetName
  datasetShort
}))
processedDataCompiled <- processedDataCompiled[!(processedDataCompiled$dsName %in% relevantSensitiveData),]
write_sf(processedDataCompiled, file.path(extFolderName, "speciesDataProcessed.gpkg"), append = FALSE)


###--------------------###
### 7. update JSON    ####
###--------------------###

finalDataSummary <- st_drop_geometry(processedDataCompiled) %>%
  group_by(dsName, taxa) %>%
  summarise(totalObs = n(),
            totalRec = sum(individualCount > 0),
            totalSpecies = n_distinct(simpleScientificName)) %>%
  as.data.frame()

finalDataSummary2 <- st_drop_geometry(processedDataCompiled) %>%
  group_by(dsName, dataType) %>%
  tally()
finalDataSummary2$processing <- unlist(lapply(finalDataSummary2$dsName, FUN = function(x) {
  unique(speciesData$processing[speciesData$name == x])
}))

# Add summary for subgroups
subGroupSummary <- lapply(subGroups, FUN = function(x) {
  firstGo <- processedDataCompiled %>% 
    filter(acceptedScientificName %in% subGroupDF[subGroupDF[,x], "GBIFName"])
  onlyPres <- processedDataCompiled %>% 
    filter(acceptedScientificName %in% subGroupDF[subGroupDF[,x], "GBIFName"] & individualCount == 1)
  list(n_rec = nrow(firstGo), n_obs = nrow(onlyPres),
       n_species = length(unique(firstGo$acceptedScientificName)))
}) |> setNames(subGroups)


firstup <- function(x) {
  substr(x, 1, 1) <- toupper(substr(x, 1, 1))
  x
}
finalDataSummary2$processingScript <- ifelse(finalDataSummary2$processing == "presenceOnly", NA,
                                             paste0("https://github.com/gjearevoll/BioDivMapping/blob/main/functions/process",firstup(finalDataSummary2$processing),".R"))

# read existing json
json_ls <- jsonlite::fromJSON(file.path(extFolderName, "metadata.json"))

# define json content
json_ls$step_1b <- list(
  n_datasets = length(countedData2),
  n_total_obs = nrow(processedDataCompiled[processedDataCompiled$individualCount > 0,]),
  n_total_rec = nrow(processedDataCompiled),
  n_total_species = length(unique(processedDataCompiled$simpleScientificName)),
  n_total_threatened_obs = nrow(processedDataCompiled[processedDataCompiled$individualCount > 0 & !is.na(processedDataCompiled$threatenedListStatus),]),
  n_total_threatened_rec = nrow(processedDataCompiled[!is.na(processedDataCompiled$threatenedListStatus),]),
  n_total_threatened_species =  length(unique(processedDataCompiled$simpleScientificName[!is.na(processedDataCompiled$threatenedListStatus)])),
  dataset_summary = list(
    dataset = finalDataSummary$dsName,
    taxa = finalDataSummary$taxa,
    n_total_obs = finalDataSummary$totalObs,
    n_total_rec = finalDataSummary$totalRec,
    n_total_species = finalDataSummary$totalSpecies
  ),
  dataset_processing = list(
    dataset = finalDataSummary2$dsName,
    dataset_category = finalDataSummary2$dataType,
    dataset_processing = finalDataSummary2$processingScript
  ),
  subGroupSummaries = subGroupSummary
  
)

# write json
jsonlite:::write_json(json_ls,
                      file.path(extFolderName, "metadata.json"), 
                      pretty = TRUE)


