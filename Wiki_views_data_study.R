########################################
## Derive information on Wikipedia views
## For birds and mammals
########################################

## install the development version of waxer
#remotes::install_github("wikimedia/waxer@main")
#remotes::update_packages(packages = "waxer")

## Load packages
library(waxer)
library(WikidataR)
library(berryFunctions)

## ---------------------------------------------------------------------------------------------------------

## Function to calculate number of Wikipedia page views, based on page name for species
n_page_views <- function(species_page_name){
  
  ## Will the function for page views return an error
  error_page_views <- is.error(pageviews <- wx_page_views(
    project = "en.wikipedia",
    page_name = c(species_page_name),
    access_method = "all",
    agent_type = "user",
    start_date = "20250101",
    end_date = "20251231"
  ))
  
  if(error_page_views == FALSE) {
    
    ## Are there any redirects
    redirects <- is.error(pageviews <- wx_page_views(
      project = "en.wikipedia",
      page_name = c(species_page_name),
      access_method = "all",
      agent_type = "user",
      start_date = "20250101",
      end_date = "20251231",
      include_redirects = TRUE
    ))
    
    ## Obtain information on page views
    ## Using data on redirects when available
    if(redirects){
      pageviews <- wx_page_views(
        project = "en.wikipedia",
        page_name = c(species_page_name),
        access_method = "all",
        agent_type = "user",
        start_date = "20250101",
        end_date = "20251231"
      )
    } else {
      pageviews <- wx_page_views(
        project = "en.wikipedia",
        page_name = c(species_page_name),
        access_method = "all",
        agent_type = "user",
        start_date = "20250101",
        end_date = "20251231",
        include_redirects = TRUE
      )
    }
    
    ## Sum the wikipedia views
    n_views <- sum(pageviews$views)
    
  } else {
    
    ## If the function gives an error, n_views will be NA
    n_views <- NA
  }
  
  return(n_views)
  
}

## ---------------------------------------------------------------------------------------------------------

## Load data with species names
WTP_data <- readRDS("WTP_data.rds")

## Change "NA" to NA
for(i in 1:ncol(WTP_data)){
  WTP_data[which(WTP_data[,i]  == "NA"), i] <- NA
}

## Make dataframe to insert data on Wikipedia views
Wiki_data_species <- data.frame(Species = sort(unique(WTP_data$Species)), id = NA, URL = NA, page_name = NA, property_taxon_rank = NA, property_taxon_name = NA, n_views = NA, language = "en")

## Change names of species to match Wikipedia page
Wiki_data_species$Species[which(Wiki_data_species$Species == "Canis rufus")] <- "Canis lupus rufus"
Wiki_data_species$Species[which(Wiki_data_species$Species == "Grus antigone")] <- "Antigone antigone"
Wiki_data_species$Species[which(Wiki_data_species$Species == "Neomonachus schauinslandi")] <- "Monachus schauinslandi"

## Loop over species
for(i in 1:nrow(Wiki_data_species)){
  
  ## Obtain information on wikidata page
  page_name <- find_item(Wiki_data_species$Species[i], language = "en")
  
  ## Change page name for species for which taxonomy has changed

  if(length(page_name) > 0){
    
    for(k in 1:length(page_name)){
      
      ## Derive URL and name of the wikipedia page for the scientific name of the species
      Wiki_data_species$id[i] <- page_name[[k]]$id
      Wiki_data_species$URL[i] <- page_name[[k]]$url
      
      ## Get list of properties of Wikipedia page
      item <- get_item(Wiki_data_species$id[i])
      properties_names <- list_properties(item)[[1]]
      
      ## Extract claims for P105 (taxon rank)
      if("P105" %in% properties_names){
        claim_P105 <- extract_claims(items = item, claims = "P105")
        Wiki_data_species$property_taxon_rank[i] <- data.frame(get_names_from_properties(claim_P105))$value[1]
      } 
      
      ## Extract claims for P225 (taxon name)
      if("P225" %in% properties_names){
        claim_P225 <- extract_claims(items = item, claims = "P225")
        Wiki_data_species$property_taxon_name[i] <- claim_P225[[1]]$P225.x$mainsnak$datavalue$value
      }
      
      ## Info on available languages of Wikipedia pages
      language_info <- wd_query(Wiki_data_species$id[i])[[7]]
      
      if(length(language_info) > 0){
        
        ## Dataframe of names of Wikipedia pages in different languages
        language_page <- sapply(sapply(language_info, "[", 1), "[", 1)
        language_page <- gsub("wiki", "", language_page)
        species_names <- sapply(sapply(language_info, "[", 2), "[", 1)
        species_names_wiki <- data.frame(language = language_page, name = species_names)
        species_names_wiki <- species_names_wiki[which(grepl("quote", species_names_wiki$language) == FALSE),]
        species_names_wiki <- species_names_wiki[which(species_names_wiki$language %in% c("commons", "runews", "species", "bnbooks") == FALSE),]
        
        if(any(species_names_wiki$language == "en")){
          
          ## Use name of english wikipedia
          Wiki_data_species$page_name[i] <- species_names_wiki$name[which(species_names_wiki$language == "en")]

          ## Calculate number of page views
          Wiki_data_species$n_views[i] <- n_page_views(Wiki_data_species$page_name[i])
          
          break
          
          
        } else {
          
          ## If there is no English Wikipedia page, check if there are Wikipedia views when we search on the label name
          Wiki_data_species$page_name[i] <- page_name[[1]]$label
          Wiki_data_species$n_views[i] <- n_page_views(Wiki_data_species$page_name[i])
          if(!is.na(Wiki_data_species$n_views[i])) break
          
        }
        
      } else {
        
        ## When there is no language information, there might still be a wikipedia page
        Wiki_data_species$page_name[i] <- page_name[[1]]$label
        
        ## Calculate number of page views
        Wiki_data_species$n_views[i] <- n_page_views(Wiki_data_species$page_name[i])
        
        ## Stop when the number of page views is not NA
        if(!is.na(Wiki_data_species$n_views[i])) break
        
      }
      
    }
    
  }
  
  ## Iteration number
  cat("\r", i, "out of", nrow(Wiki_data_species))
  
}

## Species with NA values for Wikipedia views
Wiki_data_species[which(is.na(Wiki_data_species$n_views)),]
