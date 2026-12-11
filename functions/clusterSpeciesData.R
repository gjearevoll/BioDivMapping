#' @title \emph{clusterSpeciesData}: clusters species based on their distribution from the data download

#' @description Here we cluster species into groups based on the distribution given by the GBIF presence data
#'
#' @param focalTaxon The focal taxon table.
#' @param speciesData A processed species dataset.
#' @param baseRaster An empty space raster to project our data onto.
#' @param speciesPerCluster The average number of species per cluster-
#' 
#' 
#' @return A list containing a new speciesData list and a new focal Taxon list
#'

num_to_letters <- function(n) {
  numberSelected <- ifelse(n <= 0, "", paste0(Recall((n - 1) %/% 26), LETTERS[(n - 1) %% 26 + 1]))
  ifelse(numberSelected > 26, paste0(substr(numberSelected, 1,1), tolower(substr(numberSelected,2,2))), numberSelected)
}


clusterSpeciesData <- function(focalTaxon, speciesData, baseRaster, speciesPerCluster) {
  # Define taxa that need clustering
  allTaxa <- unique(focalTaxon$taxa)
  
  # Get species data as one full species list
  speciesDataPresence <- do.call(rbind, lapply(speciesData, FUN = function(x) {
    if (x$dataType[1] != "PO") {
      return(x[x$individualCount > 0, c("simpleScientificName", "taxa")])
    } else {
      return(x[, c("simpleScientificName", "taxa")])
    }
  }))
  
  for (ft in allTaxa) {
    
    # Check whetherr there are enough species for clustering
    taxaData <- speciesDataPresence[speciesDataPresence$taxa %in% ft,]
    speciesInTaxa <- unique(taxaData$simpleScientificName)
    speciesInTaxa <- speciesInTaxa[!is.na(speciesInTaxa)]
    if (length(speciesInTaxa) < speciesPerCluster) {next} else {
      
      # Get number clusters
      nClusters <- ceiling(length(speciesInTaxa)/speciesPerCluster)
      cat("\nStarting to create",nClusters,"clusters of",length(speciesInTaxa),"species")
      cat("\nVectorising presence data")
      # Start by vectorising and aggregating occurrences  
      taxaDataV <- vect(taxaData)
      # Now create raster layers
      allSpeciesDist <- lapply(speciesInTaxa, FUN = function(sp) {
        #cat("\nCreating species rasters")
        speciesNumber <- which(speciesInTaxa == sp)
        if (speciesNumber %% 40 == 0) {
          cat(speciesNumber, "species maps completed. Run is",round(100*speciesNumber/length(speciesInTaxa)),"percent finished\n")
        }
        focalSpecies <- taxaDataV[taxaDataV$simpleScientificName %in% sp,]
        focalSpeciesR <- aggregate(rasterize(focalSpecies, baseRaster), 4, na.rm = T)
        returnRaster <- ifel(is.na(focalSpeciesR), 0 ,1)
        if (minmax(returnRaster)[2] == 0) {return(NA)}
        return(returnRaster)
      })
      allSpeciesDist2 <- rast(allSpeciesDist[!is.na(allSpeciesDist)]) |> setNames(speciesInTaxa[!is.na(allSpeciesDist)])
      
      
      corMatrix <- layerCor(allSpeciesDist2, "pearson", na.rm=TRUE)
      
      cat("\nCreating distance matrix")
      dist_matrix <- as.dist(1 - abs(corMatrix$correlation))
      hc <- hclust(dist_matrix, method = "complete") # methods: "complete", "ward.D2", "average", etc.
      
      cat("\nCreating species clusters")
      species_groups <- cutree(hc, k = nClusters)
      taxa_codes <- num_to_letters(1:nClusters)
      taxa_codes <- ifelse(nchar(taxa_codes) == 2, paste0(substr(taxa_codes, 1,1), tolower(substr(taxa_codes,2,2))), taxa_codes)
      groupTable <- data.frame(species = names(species_groups), cluster = paste0(ft, num_to_letters(species_groups)), row.names = NULL)
      
      # Now go through the taxa table and reassign taxa names
      speciesData <- lapply(speciesData, FUN = function(ds) {
        ds$taxa[ds$simpleScientificName %in% groupTable$species] <- groupTable$cluster[match(ds$simpleScientificName[ds$simpleScientificName %in% groupTable$species], groupTable$species)]
        return(ds)
      })
      
      # Now edit focalTaxon to refelct new species names
      focalTaxaFT <- do.call("rbind", replicate(nClusters, focalTaxon[focalTaxon$taxa %in% ft,], simplify = FALSE))
      
      focalTaxaFT$taxa <- paste0(ft,  num_to_letters(1:nClusters))
      focalTaxon <- focalTaxon[!(focalTaxon$taxa %in% ft),]
      focalTaxon <- rbind(focalTaxon, focalTaxaFT)
    }
  }
  
  speciesDatafocalTaxon <- list(speciesData = speciesData, focalTaxon = focalTaxon)
  
  return(speciesDatafocalTaxon)
}
