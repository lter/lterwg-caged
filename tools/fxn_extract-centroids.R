#' @title Extract Among-Group Spatial Median Distances
#' 
#' @description Extracts the distance between the spatial medians of each pair of groups from beta dispersion calculated by `calc_betadisp` custom function.
#' 
#' @param betadisp (betadisper) beta dispersion object calculated by `calc_betadisp`. Can be `NULL`
#' @param floor (numeric) minimum number of replicates for which to return distances. Inclusive of provided value (e.g., `floor = 4` will return distances among groups with n = 4 data)
#' 
#' @return (dataframe) one row per pair of groups with the names of the compared groups and the distance between their spatial medians. Has one row of `NA` if 'betadisp' is `NULL` or contains fewer than two groups
#' 
extract_centroids <- function(betadisp = NULL, floor = 4){
  
  # Error if beta dispersion is provided but is not the right class
  if(is.null(betadisp) != TRUE && "betadisper" %in% class(betadisp) != TRUE)
    stop("'betadisp' must be either NULL or the object returned by `calc_betadisp`")
  
  # Error if floor is missing and/or not numeric and/or more than one value is provided
  if(is.null(floor) || is.numeric(floor) != TRUE || length(floor) != 1)
    stop("'floor' must be provided as a single number")
  
  # Extract among-group distances _if_ there are at least two groups
  if(is.null(betadisp) != TRUE && length(levels(betadisp$group)) >= 2){
    
    # Identify real (positive eigenvalue) and imaginary (negative eigenvalue) axes
    beta_axes_real <- betadisp$eig > 0

    # Get squared distances among group-level centroids on the real axes
    beta_centroid_sq <- dist(betadisp$centroids[, beta_axes_real, drop = FALSE])^2

    # Subtract squared distances on the imaginary axes (if there are any)
    if(any(beta_axes_real != TRUE)){
      beta_centroid_sq <- beta_centroid_sq - dist(betadisp$centroids[, beta_axes_real != TRUE, drop = FALSE])^2 }

    # Negative squared distances become zero (as in `vegan::betadisper`)
    beta_centroid_sq[beta_centroid_sq < 0] <- 0

    # Back-transform into distances
    beta_centroid_dists <- sqrt(beta_centroid_sq)
    
    # Get distances and groups
    beta_centroid_mat <- as.matrix(beta_centroid_dists)
    beta_centroid_pairs <- which(lower.tri(beta_centroid_mat), arr.ind = TRUE)
    beta_centroid_grp1 <- rownames(beta_centroid_mat)[beta_centroid_pairs[, 1]]
    beta_centroid_grp2 <- colnames(beta_centroid_mat)[beta_centroid_pairs[, 2]]
    
    # Identify number of replicates
    reps <- table(betadisp$group)
    
    # Put into table format
    beta_centroids <- data.frame(
      centroid.group1 = beta_centroid_grp1,
      centroid.group2 = beta_centroid_grp2,
      spatial.median.diffs = beta_centroid_mat[beta_centroid_pairs] ) %>% 
      # Replace values below the relevant number of replicates with NA
      dplyr::mutate(spatial.median.diffs = ifelse(
        as.numeric(reps[beta_centroid_grp1]) < floor | as.numeric(reps[beta_centroid_grp2]) < floor,
        yes = NA, no = spatial.median.diffs))
    
    # Otherwise, give back an empty table
  } else {
    beta_centroids <- data.frame(
      centroid.group1 = NA,
      centroid.group2 = NA,
      spatial.median.diffs = NA)
  }
  
  # Return that object
  return(beta_centroids)
  
} # Close function

# End ----
