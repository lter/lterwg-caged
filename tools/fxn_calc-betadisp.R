#' @title Calculate Beta Dispersion
#' 
#' @description Calculates beta dispersion for provided (long-format) community data.
#' 
#' @param df (dataframe-like) long-format dataframe of community comp.
#' @param floor (numeric) minimum number of replicates for which to calculate beta dispersion. Inclusive of provided value (e.g., `floor = 4` will calculate beta dispersion for n = 4 data)
#' @param group_col (character) name of column in 'df' containing groups (likely treatments)
#' @param taxa_col (character) name of column in 'df' containing taxonomic ID
#' @param abun_col (character) name of column in 'df' containing numeric abundance values. (e.g., species, functional group, etc.)
#' @param dist_method (character) distance method shorthand accepted by `vegan::vegdist`
#' 
#' @return (betadisper) object returned by `vegan::betadisper`. `NULL` if there are fewer replicates than 'floor'
#' 
calc_betadisp <- function(df = NULL, floor = 4, 
  group_col = NULL, taxa_col = NULL, abun_col = NULL,
  dist_method = "bray"){
  
  # Error if missing data or df is not provided as a dataframe-like object
  if(is.null(df) || "data.frame" %in% class(df) != TRUE)
    stop("'df' must be provided as a dataframe-like object")
  
  # Error if floor is missing and/or not numeric and/or more than one value is provided
  if(is.null(floor) || is.numeric(floor) != TRUE || length(floor) != 1)
    stop("'floor' must be provided as a single number")

  # Error if needed columns are not found in the data
  if(group_col %in% names(df) != TRUE)
    stop("'group_col' must exactly match a column name in 'df'")
  if(taxa_col %in% names(df) != TRUE)
    stop("'taxa_col' must exactly match a column name in 'df'")
  if(abun_col %in% names(df) != TRUE || is.numeric(df[[abun_col]]) != TRUE)
    stop("'abun_col' must exactly match a column name in 'df' and be numeric")
  
  # Identify all column names other than the specifically needed columns
  misc_cols <- setdiff(x = names(df), y = c(group_col, taxa_col, abun_col))
  
  # Get a wide format variant of the community data
  df_wide <- tidyr::pivot_wider(df, names_from = {{taxa_col}}, 
    values_from = {{abun_col}}, values_fill = 0)
  
  # And a 'community only' variant
  comm_wide <- dplyr::select(df_wide, -dplyr::all_of(c(group_col, misc_cols)))
  
  # Calculate beta dispersion _if_ there are enough reps
  if(nrow(comm_wide) >= floor){
    
    # Get distance/dissimilarity matrix
    dist_val <- vegan::vegdist(x = comm_wide, method = dist_method)
    
    # Calculate beta dispersion
    beta_val <- vegan::betadisper(d = dist_val, group = as.factor(df_wide[[group_col]]),
      type = "median", bias.adjust = FALSE, sqrt.dist = FALSE, add = FALSE)
    
    # Otherwise, give back a null value
  } else { beta_val <- NULL }
  
  # Return that object
  return(beta_val)
  
} # Close function

# End ----
