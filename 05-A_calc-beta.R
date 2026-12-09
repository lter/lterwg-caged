## --------------------------------------------------------------- ##
# CAGED Beta Dispersion Calculation
## --------------------------------------------------------------- ##
# Purpose:
## Calculate beta dispersion within experiment and within caging treatment

## ------------------------------------------- ##
# Housekeeping ----
## ------------------------------------------- ##

# Load libraries
librarian::shelf(tidyverse, magrittr, vegan, supportR)

# Create needed folders
source(file = file.path("00_setup.R"))

# Clear environment + collect garbage
rm(list = ls()); gc()

# Load needed tool(s)
purrr::walk(.x = dir(path = "tools", pattern = "fxn_"),
  .f = ~ source(file.path("tools", .x)) )

# Define the minimum number of replicates for which we want to calculate beta dispersion
## Inclusive of this number (so 5 becomes >= 5)
min_reps <- 4

# Define maximum number of allowed pseudoreps _without_ averaging across them
## Necessary for preserving pseudoreps when there are few and averaging across them when there are many
## Inclusive of this number (so 5 is >= 5)
max_pseudoreps <- 5

# What distance method do we want to use?
pref_dist_method <- "bray"

# Read in data
beta_v1 <- read.csv(file.path("data", "04_caged_zero-filled.csv"))

# Check structure
dplyr::glimpse(beta_v1)

# Check what data made it through 04
unique(beta_v1$source) # 121
unique(beta_v1$exp.name) # 367

## ------------------------------------------- ##
# Data Preparation ----
## ------------------------------------------- ##

# Bray-Curtis starts to run into issues when replicates have a total abundance of zero
# So we'll make a fake taxon with negligible abundance and add it to all of the data
fake_abun <- beta_v1 %>% 
  dplyr::select(-taxa, -abundance) %>% 
  dplyr::distinct() %>% 
  dplyr::mutate(taxa = "FAKE.SPECIES_added.to.solve.BC.algebra.problem",
    abundance = 0.01)

# Check structure
dplyr::glimpse(fake_abun)

# Attach the fake abundances to the real data
## This means experiments that would have had two (or more) zero-abundance reps now have one non-zero abundance
## (i.e., the fake species/abundance that we just added!)
beta_v2 <- dplyr::bind_rows(beta_v1, fake_abun)

# Re-check structure
dplyr::glimpse(beta_v2)

# How many fake abundances were inserted?
message(nrow(fake_abun), " fake abundances added (", 
  round(nrow(fake_abun) / nrow(beta_v2) * 100, digits = 2), 
  "% of the total)")

## ------------------------------------------- ##
# Calculate Beta Dispersion ----
## ------------------------------------------- ##

# Create a list for storing outputs
beta_des1_list <- list()
beta_des2_list <- list()
beta_des3_list <- list()
beta_des4_list <- list()
beta_name_list <- list()
cent_list <- list()

# Loop across original data source
for(focal_src in sort(unique(beta_v2$source))){
  # focal_src <- "alderson_netherlands_saltwaterlake_2018-2023_geese_vegetation.csv"
  
  # Progress message
  message("Processing source '", focal_src, "'")
  
  # Subset data to focal source
  src_sub <- dplyr::filter(beta_v2, source == focal_src)

  # Loop across study years
  for(focal_yr in sort(unique(src_sub$year))){
    # focal_yr <- "2023"
  
    # Subset to focal year
    yr_sub <- dplyr::filter(src_sub, year == focal_yr)
    
    ## ------------------------ ##
    # Beta Disp for Design 1 ----
    ## ------------------------ ##
    
    # Loop across most granular level of experimental design
    for(focal_des1 in unique(yr_sub$exp.design.1)){
      # focal_des1 <- "1_control__3__9"
      
      # Subset yet again
      des1_sub <-  dplyr::filter(yr_sub, exp.design.1 == focal_des1)
      
      # Calculate beta dispersion
      des1_disp <- calc_betadisp(df = des1_sub, floor = min_reps,
          group_col = "cage.treatment_orig", taxa_col = "taxa", abun_col = "abundance",
          dist_method = pref_dist_method)

      # Extract distances to the spatial medians
      des1_beta <- extract_dists(betadisp = des1_disp, df = des1_sub, floor = min_reps,
          group_col = "cage.treatment_orig", taxa_col = "taxa", abun_col = "abundance",
          result_prefix = "exp.design.1") %>%
        # Wrangle that output slightly
        tidy_betadisp(beta = ., result_prefix = "exp.design.1")

      # Extract distances among the spatial medians
      des1_cent <- extract_centroids(betadisp = des1_disp, floor = min_reps) %>%
        # Attach identifying information
        dplyr::mutate(source = focal_src, year = focal_yr,
          betadisp.design.level = "exp.design.1", betadisp.design.value = focal_des1,
          .before = dplyr::everything())

      # Add to lists
      beta_des1_list[[paste0(focal_src, focal_des1)]] <- des1_beta
      cent_list[[paste0(focal_src, "_exp.design.1_", focal_des1)]] <- des1_cent
      
    } # Close "exp.design.1" loop
  
    ## ------------------------ ##
    # Beta Disp for Design 2 ----
    ## ------------------------ ##
    
    # Loop across experimental design level 2
    for(focal_des2 in unique(yr_sub$exp.design.2)){
      # focal_des2 <- "1_control__1"
      
      # Subset yet again
      des2_sub <- dplyr::filter(yr_sub, exp.design.2 == focal_des2)
      
      # Calculate beta dispersion
      des2_disp <- calc_betadisp(df = des2_sub, floor = min_reps,
          group_col = "cage.treatment_orig", taxa_col = "taxa", abun_col = "abundance",
          dist_method = pref_dist_method)

      # Extract distances to the spatial medians
      des2_beta <- extract_dists(betadisp = des2_disp, df = des2_sub, floor = min_reps,
          group_col = "cage.treatment_orig", taxa_col = "taxa", abun_col = "abundance",
          result_prefix = "exp.design.2") %>%
        # Wrangle that output slightly
        tidy_betadisp(beta = ., result_prefix = "exp.design.2")

      # Extract distances among the spatial medians
      des2_cent <- extract_centroids(betadisp = des2_disp, floor = min_reps) %>%
        # Attach identifying information
        dplyr::mutate(source = focal_src, year = focal_yr,
          betadisp.design.level = "exp.design.2", betadisp.design.value = focal_des2,
          .before = dplyr::everything())

      # Add to lists
      beta_des2_list[[paste0(focal_src, focal_des2)]] <- des2_beta
      cent_list[[paste0(focal_src, "_exp.design.2_", focal_des2)]] <- des2_cent
      
    } # Close "exp.design.2" loop
  
    ## ------------------------ ##
    # Beta Disp for Design 3 ----
    ## ------------------------ ##
    
    # Loop across experimental design level 3
    for(focal_des3 in unique(yr_sub$exp.design.3)){
      # focal_des3 <- "2_control"
      
      # Subset yet again
      des3_sub <- dplyr::filter(yr_sub, exp.design.3 == focal_des3)
      
      # Identify the number of psuedoreplicates at lower design levels
      des3_pseudorep_ct <- des3_sub %>% 
        dplyr::group_by(exp.design.2) %>% 
        dplyr::summarize(des1.ct = length(unique(exp.design.1)),
          .groups = "drop")
      
      # If there are X pseudoreplicates...
      if(any(des3_pseudorep_ct$des1.ct >= max_pseudoreps) & 
          length(unique(des3_sub$exp.design.2)) > 1){
        
        # Average across experimental design 1 (within exp. design 2 levels)
        des3_sub %<>% 
          dplyr::group_by(dplyr::across(dplyr::all_of(setdiff(x = names(yr_sub), 
            y = c("exp.design.1", "abundance"))))) %>% 
          dplyr::summarize(abundance = mean(abundance, na.rm = TRUE),
            .groups = "drop")
        
      } # Close conditional aggregation
      
      # Calculate beta dispersion
      des3_disp <- calc_betadisp(df = des3_sub, floor = min_reps,
          group_col = "cage.treatment_orig", taxa_col = "taxa", abun_col = "abundance",
          dist_method = pref_dist_method)

      # Extract distances to the spatial medians
      des3_beta <- extract_dists(betadisp = des3_disp, df = des3_sub, floor = min_reps,
          group_col = "cage.treatment_orig", taxa_col = "taxa", abun_col = "abundance",
          result_prefix = "exp.design.3") %>%
        # Wrangle that output slightly
        tidy_betadisp(beta = ., result_prefix = "exp.design.3")

      # Extract distances among the spatial medians
      des3_cent <- extract_centroids(betadisp = des3_disp, floor = min_reps) %>%
        # Attach identifying information
        dplyr::mutate(source = focal_src, year = focal_yr,
          betadisp.design.level = "exp.design.3", betadisp.design.value = focal_des3,
          .before = dplyr::everything())

      # Add to lists
      beta_des3_list[[paste0(focal_src, focal_des3)]] <- des3_beta
      cent_list[[paste0(focal_src, "_exp.design.3_", focal_des3)]] <- des3_cent
      
    } # Close "exp.design.3" loop
  
    ## ------------------------ ##
    # Beta Disp for Design 4 ----
    ## ------------------------ ##
    
    # Loop across experimental design level 4
    for(focal_des4 in unique(yr_sub$exp.design.4)){
      # focal_des4 <- "1_control"
      
      # Subset yet again
      des4_sub <- dplyr::filter(yr_sub, exp.design.4 == focal_des4)  
      
      # Identify the number of psuedoreplicates at lower design levels
      des4_pseudorep_ct <- des4_sub %>% 
        dplyr::group_by(exp.design.3, exp.design.2) %>% 
        dplyr::summarize(des1.ct = length(unique(exp.design.1)),
          .groups = "drop")
      
      # If there are X pseudoreplicates...
      if(any(des4_pseudorep_ct$des1.ct >= max_pseudoreps) & 
          length(unique(des4_sub$exp.design.2)) > 1){
        
        # Average across experimental design 1 (within exp. design 2 levels)
        des4_sub %<>% 
          dplyr::group_by(dplyr::across(dplyr::all_of(setdiff(x = names(yr_sub), 
            y = c("exp.design.1", "abundance"))))) %>% 
          dplyr::summarize(abundance = mean(abundance, na.rm = TRUE),
            .groups = "drop")
        
      } # Close conditional aggregation
      
      # Re-identify the number of psuedoreplicates at design level 2
      des4_pseudorep_ct <- des4_sub %>% 
        dplyr::group_by(exp.design.3) %>% 
        dplyr::summarize(des2.ct = length(unique(exp.design.2)),
          .groups = "drop")
      
      # If there are X pseudoreplicates...
      if(any(des4_pseudorep_ct$des2.ct >= max_pseudoreps) & 
          length(unique(des4_sub$exp.design.3)) > 1){
        
        # Average across experimental design 2 (within exp. design 3 levels)
        des4_sub %<>% 
          dplyr::group_by(dplyr::across(dplyr::all_of(setdiff(x = names(yr_sub), 
            y = c(paste0("exp.design.", 1:2), "abundance"))))) %>% 
          dplyr::summarize(abundance = mean(abundance, na.rm = TRUE),
            .groups = "drop")
        
      } # Close conditional aggregation
      
      # Calculate beta dispersion
      des4_disp <- calc_betadisp(df = des4_sub, floor = min_reps,
          group_col = "cage.treatment_orig", taxa_col = "taxa", abun_col = "abundance",
          dist_method = pref_dist_method)

      # Extract distances to the spatial medians
      des4_beta <- extract_dists(betadisp = des4_disp, df = des4_sub, floor = min_reps,
          group_col = "cage.treatment_orig", taxa_col = "taxa", abun_col = "abundance",
          result_prefix = "exp.design.4") %>%
        # Wrangle that output slightly
        tidy_betadisp(beta = ., result_prefix = "exp.design.4")

      # Extract distances among the spatial medians
      des4_cent <- extract_centroids(betadisp = des4_disp, floor = min_reps) %>%
        # Attach identifying information
        dplyr::mutate(source = focal_src, year = focal_yr,
          betadisp.design.level = "exp.design.4", betadisp.design.value = focal_des4,
          .before = dplyr::everything())

      # Add to lists
      beta_des4_list[[paste0(focal_src, focal_des4)]] <- des4_beta
      cent_list[[paste0(focal_src, "_exp.design.4_", focal_des4)]] <- des4_cent
      
    } # Close "exp.design.4" loop
    
    ## ------------------------ ##
    # Beta Disp for Exp.Name ----
    ## ------------------------ ##
    
    # Loop across experimental design level 4
    for(focal_name in unique(yr_sub$exp.name)){
      # focal_name <- "alberti_argentina_mudflat_2012_snailgrazers_microalgae.csv"
      
      # Subset yet again
      name_sub <- dplyr::filter(yr_sub, exp.name == focal_name)
      
      # Identify the number of psuedoreplicates at lower design levels
      name_pseudorep_ct <- name_sub %>% 
        dplyr::group_by(exp.design.4, exp.design.3, exp.design.2) %>% 
        dplyr::summarize(des1.ct = length(unique(exp.design.1)),
          .groups = "drop")
      
      # If there are X pseudoreplicates...
      if(any(name_pseudorep_ct$des1.ct >= max_pseudoreps) & 
          length(unique(name_sub$exp.design.2)) > 1){

        # Average across experimental design 1 (within exp. design 2 levels)
        name_sub %<>% 
          dplyr::group_by(dplyr::across(dplyr::all_of(setdiff(x = names(yr_sub), 
            y = c("exp.design.1", "abundance"))))) %>% 
          dplyr::summarize(abundance = mean(abundance, na.rm = TRUE),
            .groups = "drop")
        
      } # Close conditional aggregation
      
      # Re-identify the number of psuedoreplicates at design level 2
      name_pseudorep_ct <- name_sub %>% 
        dplyr::group_by(exp.design.4, exp.design.3) %>% 
        dplyr::summarize(des2.ct = length(unique(exp.design.2)),
          .groups = "drop")
      
      # If there are X pseudoreplicates...
      if(any(name_pseudorep_ct$des2.ct >= max_pseudoreps) & 
          length(unique(name_sub$exp.design.3)) > 1){

        # Average across experimental design 2 (within exp. design 3 levels)
        name_sub %<>% 
          dplyr::group_by(dplyr::across(dplyr::all_of(setdiff(x = names(yr_sub), 
            y = c(paste0("exp.design.", 1:2), "abundance"))))) %>% 
          dplyr::summarize(abundance = mean(abundance, na.rm = TRUE),
            .groups = "drop")
        
      } # Close conditional aggregation
      
      # Re-re-identify the number of psuedoreplicates at design level 3
      name_pseudorep_ct <- name_sub %>% 
        dplyr::group_by(exp.design.4) %>% 
        dplyr::summarize(des3.ct = length(unique(exp.design.3)),
          .groups = "drop")
      
      # If there are X pseudoreplicates...
      if(any(name_pseudorep_ct$des3.ct >= max_pseudoreps) & 
          length(unique(name_sub$exp.design.4)) > 1){
        
        # Average across experimental design 3 (within exp. design 4 levels)
        name_sub %<>% 
          dplyr::group_by(dplyr::across(dplyr::all_of(setdiff(x = names(yr_sub), 
            y = c(paste0("exp.design.", 1:3), "abundance"))))) %>% 
          dplyr::summarize(abundance = mean(abundance, na.rm = TRUE),
            .groups = "drop")
        
      } # Close conditional aggregation
      
      # Calculate beta dispersion
      name_disp <- calc_betadisp(df = name_sub, floor = min_reps,
          group_col = "cage.treatment_orig", taxa_col = "taxa", abun_col = "abundance",
          dist_method = pref_dist_method)

      # Extract distances to the spatial medians
      name_beta <- extract_dists(betadisp = name_disp, df = name_sub, floor = min_reps,
          group_col = "cage.treatment_orig", taxa_col = "taxa", abun_col = "abundance",
          result_prefix = "exp.name") %>%
        # Wrangle that output slightly
        tidy_betadisp(beta = ., result_prefix = "exp.name")

      # Extract distances among the spatial medians
      name_cent <- extract_centroids(betadisp = name_disp, floor = min_reps) %>%
        # Attach identifying information
        dplyr::mutate(source = focal_src, year = focal_yr,
          betadisp.design.level = "exp.name", betadisp.design.value = focal_name,
          .before = dplyr::everything())

      # Add to lists
      beta_name_list[[paste0(focal_src, focal_name)]] <- name_beta
      cent_list[[paste0(focal_src, "_exp.name_", focal_name)]] <- name_cent
      
    } # Close "exp.name" loop
  } # Close year loop
} # Close source loop

## ------------------------------------------- ##
# Process Calculation Output Lists ----
## ------------------------------------------- ##

# Do some minor processing on the output lists and unlist them
## Design 1 Betas
beta_des1 <- purrr::list_rbind(x = beta_des1_list)
## Design 2 Betas
beta_des2 <- purrr::list_rbind(x = beta_des2_list)
## Design 3 Betas
beta_des3 <- purrr::list_rbind(x = beta_des3_list)
## Design 4 Betas
beta_des4 <- purrr::list_rbind(x = beta_des4_list)
## Exp Name Betas
beta_expname <- purrr::list_rbind(x = beta_name_list)

# Check the structure of one
dplyr::glimpse(beta_des1)

# Add these to a list (useful later)
beta_deslists <- list(beta_des1, beta_des2, beta_des3, beta_des4, beta_expname)

# Unlist them to create an 'all scales' table
beta_allscales <- purrr::list_rbind(x = beta_deslists)

# Check structure
dplyr::glimpse(beta_allscales)

# Make an 'original vs. standard treatment' table
trt_table <- beta_allscales %>% 
  dplyr::select(source, dplyr::starts_with("cage.treatment")) %>% 
  dplyr::distinct()

# Check structure
dplyr::glimpse(trt_table)

# Unlist the among-group distances too and do some needed wrangling
cent_allscales <- purrr::list_rbind(x = cent_list) %>% 
  dplyr::filter(!is.na(centroid.group1) & !is.na(centroid.group2)) %>% 
  dplyr::left_join(x = ., y = trt_table, by = c("source", "centroid.group1" = "cage.treatment_orig")) %>% 
  dplyr::rename(centroid.group1_std = cage.treatment_std) %>% 
  dplyr::left_join(x = ., y = trt_table, by = c("source", "centroid.group2" = "cage.treatment_orig")) %>% 
  dplyr::rename(centroid.group2_std = cage.treatment_std) %>% 
  dplyr::relocate(spatial.median.diffs,
    .after = dplyr::everything())

# Check structure
dplyr::glimpse(cent_allscales)

## ------------------------------------------- ##
# Identify 'Finest Scale' of Beta Dispersion ----
## ------------------------------------------- ##
# Ultimately, we want only the best dispersion available in a given dataset
## Regardless of which design level that is for that experiment

# Make a list for storing outputs
beta_finelist <- list()

# Pare down the 'all scales' output slightly (to only instances with beta dispersion
beta_fine_v1 <- dplyr::filter(beta_allscales, !is.na(betadisp.comm.dist))

# To do this, we'll loop across sources and experiments
for(finest_src in sort(unique(beta_allscales$source))){
  # finest_src <- "spiecker_newzealand_intertidalexclosure_2017-2018_herbivores_intertidal.csv"

  # Subset to that source
  beta_fine_src <- dplyr::filter(beta_fine_v1, source == finest_src)

  # Loop across exp.names
  for(finest_name in sort(unique(beta_fine_src$exp.name))){
    # finest_name <- "TMB"
    
    # Progress message
    message("Identifying finest scale for '", finest_name, "'")
    
    # Subset the beta dispersion table to only this source
    beta_fine_sub <- dplyr::filter(beta_fine_src, exp.name == finest_name)

    # Make another subset for each design level
    beta_fine_sub_des1 <- dplyr::filter(beta_fine_sub, betadisp.design.level == "exp.design.1")
    beta_fine_sub_des2 <- dplyr::filter(beta_fine_sub, betadisp.design.level == "exp.design.2")
    beta_fine_sub_des3 <- dplyr::filter(beta_fine_sub, betadisp.design.level == "exp.design.3")
    beta_fine_sub_des4 <- dplyr::filter(beta_fine_sub, betadisp.design.level == "exp.design.4")
    beta_fine_sub_name <- dplyr::filter(beta_fine_sub, betadisp.design.level == "exp.name")
    
    # Work through the design levels sequentially (lowest to highest)
    ## And add the lowest one with beta dispersion for both standardized cage treatments to the output list
    if(
      all(unique(paste0(beta_fine_sub$exp.design.1, beta_fine_sub$cage.treatment_std)) %in% unique(paste0(beta_fine_sub_des1$exp.design.1, beta_fine_sub_des1$cage.treatment_std)))
    ){
      
      # Add to list
      beta_finelist[[paste0(finest_src, finest_name)]] <- beta_fine_sub_des1
      
      # Print a message too
      message("For '", finest_name, "' exp.design.1 was the finest level with beta dispersion for both treatments") }
    
    # Do the same for design 2
    else if(
      all(unique(paste0(beta_fine_sub$exp.design.2, beta_fine_sub$cage.treatment_std)) %in% unique(paste0(beta_fine_sub_des2$exp.design.2, beta_fine_sub_des2$cage.treatment_std)))
    ){
      beta_finelist[[paste0(finest_src, finest_name)]] <- beta_fine_sub_des2
      message("For '", finest_name, "' exp.design.2 was the finest level with beta dispersion for both treatments") }
    
    # And design 3
    else if(
      all(unique(paste0(beta_fine_sub$exp.design.3, beta_fine_sub$cage.treatment_std)) %in% unique(paste0(beta_fine_sub_des3$exp.design.3, beta_fine_sub_des3$cage.treatment_std)))
    ){
      beta_finelist[[paste0(finest_src, finest_name)]] <- beta_fine_sub_des3
      message("For '", finest_name, "' exp.design.3 was the finest level with beta dispersion for both treatments") }
    
    # And design 4
    else if(
      all(unique(paste0(beta_fine_sub$exp.design.4, beta_fine_sub$cage.treatment_std)) %in% unique(paste0(beta_fine_sub_des4$exp.design.4, beta_fine_sub_des4$cage.treatment_std)))
    ){
      beta_finelist[[paste0(finest_src, finest_name)]] <- beta_fine_sub_des4
      message("For '", finest_name, "' exp.design.4 was the finest level with beta dispersion for both treatments") }
    
    # And the experiment name
    else if(
      all(unique(paste0(beta_fine_sub$exp.name, beta_fine_sub$cage.treatment_std)) %in% unique(paste0(beta_fine_sub_name$exp.name, beta_fine_sub_name$cage.treatment_std)))
    ){
      beta_finelist[[paste0(finest_src, finest_name)]] <- beta_fine_sub_name
      message("For '", finest_name, "' exp.name was the finest level with beta dispersion for both treatments") }
    
  } # Close 'exp.name' loop
} # Close 'source' loop

# Unlist the list that we just created
beta_fine_v2 <- purrr::list_rbind(beta_finelist)

# Check structure
dplyr::glimpse(beta_fine_v2)

# Did we lose any sources?
supportR::diff_check(old = unique(beta_allscales$source), new = unique(beta_fine_v2$source))
## These are datasets that don't have both caging treatments for at least one design level

# Did we lose any experiments (from sources that were not completely dropped)?
beta_test <- dplyr::filter(beta_allscales, source %in% beta_fine_v2$source)
supportR::diff_check(old = unique(beta_test$exp.name), new = unique(beta_fine_v2$exp.name))

## ------------------------------------------- ##
# Identify 'Finest Scale' of Spatial Centroids ----
## ------------------------------------------- ##

# Pare down the 'all scales' output slightly
cent_fine_v1 <- cent_allscales %>% 
  dplyr::filter(!is.na(spatial.median.diffs)) %>% 
  dplyr::mutate(design.num = stringr::str_extract(string = betadisp.design.level, pattern = "\\d{1}")) %>% 
  dplyr::mutate(design.num = as.numeric(ifelse(is.na(design.num), yes = "5", no = design.num)))

# Check structure
dplyr::glimpse(cent_fine_v1)

# Identify the finest design level with a caged vs. uncaged comparison (within source and year)
cent_fine_levels <- cent_fine_v1 %>% 
  dplyr::filter((centroid.group1_std == "caged" & centroid.group2_std == "uncaged") |
    (centroid.group1_std == "uncaged" & centroid.group2_std == "caged")) %>% 
  dplyr::group_by(source, year) %>% 
  dplyr::summarize(design.num = min(design.num),
    .groups = "drop")

# Check structure
dplyr::glimpse(cent_fine_levels)

# Keep all centroid distances from that finest level
cent_fine_v2 <- cent_fine_v1 %>% 
  dplyr::semi_join(x = ., y = cent_fine_levels, by = c("source", "year", "design.num")) %>% 
  dplyr::select(-design.num)

# Check structure
dplyr::glimpse(cent_fine_v2)

# Did we lose any sources?
supportR::diff_check(old = unique(cent_allscales$source), new = unique(cent_fine_v2$source))
## These are datasets with no caged vs. uncaged comparison at any design level

# Did we lose any source-year combinations?
supportR::diff_check(old = unique(paste(cent_allscales$source, cent_allscales$year)),
  new = unique(paste(cent_fine_v2$source, cent_fine_v2$year)))

## ------------------------------------------- ##
# Diagnose Lost Sources ----
## ------------------------------------------- ##

# Identify lost sources
dropped_sources <- setdiff(x = unique(beta_allscales$source), y = unique(beta_fine_v2$source))

# Create a nice diagnostic output for sources that we do lose in this process
for(lost_src in dropped_sources){
  
  # Subset the 'all scales' output to just this source
  beta_lost <- dplyr::filter(beta_allscales, source == lost_src)
  
  # Generate a file name
  lost_file <- paste0("05-A_source_betadisp-failure_", lost_src)
  
  # Export locally
  write.csv(x = beta_lost, na = '', row.names = FALSE,
            file = file.path("data", "diagnostic", lost_file))
  
}

## ------------------------------------------- ##
# Diagnose Lost Experiment Names ----
## ------------------------------------------- ##

# Identify lost experiments
dropped_names <- setdiff(x = unique(beta_test$exp.name), y = unique(beta_fine_v2$exp.name))

# Create a nice diagnostic output for sources that we do lose in this process
for(lost_exp in dropped_names){
  
  # Subset the 'all scales' output to just this source
  beta_lost_tmp <- dplyr::filter(beta_allscales, !source %in% unique(dropped_sources))
  beta_lost <- dplyr::filter(beta_lost_tmp, exp.name == lost_exp)

  # Generate a file name
  lost_file <- paste0("05-A_expname_betadisp-failure_", lost_exp, ".csv")
  
  # Export locally
  write.csv(x = beta_lost, na = '', row.names = FALSE,
            file = file.path("data", "diagnostic", lost_file)) 
}

## ------------------------------------------- ##
# Export ----
## ------------------------------------------- ##

# Create final object names
beta_v99 <- beta_fine_v2
cent_v99 <- cent_fine_v2

# How many sources and exp.name got through the pipeline?
unique(beta_v99$source) # 118
unique(beta_v99$exp.name) # 357

# Identify tidy file name / path
beta_name <- "05-A_caged_beta-disp"
beta_path <- file.path("data", paste0(beta_name, "_finest-scales.csv"))

# Export locally
write.csv(x = beta_v99, row.names = FALSE, na = '', file = beta_path)

# Re-check 'all scales' structure
dplyr::glimpse(beta_allscales)

# Export locally
write.csv(x = beta_allscales, na = '', row.names = FALSE,
  file = file.path("data", paste0(beta_name, "_all-scales.csv")))

# Re-check among-group distance structure
dplyr::glimpse(cent_allscales)

# Identify centroid tidy file name / path
cent_name <- "05-A_caged_centroid-dists"
cent_path <- file.path("data", paste0(cent_name, "_finest-scales.csv"))

# Export locally
write.csv(x = cent_v99, row.names = FALSE, na = '', file = cent_path)

# Re-check 'all scales' structure
dplyr::glimpse(cent_allscales)

# Export locally
write.csv(x = cent_allscales, na = '', row.names = FALSE,
  file = file.path("data", paste0(cent_name, "_all-scales.csv")))

# End ----
