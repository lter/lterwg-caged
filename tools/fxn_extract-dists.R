#' @title Extract Beta Dispersion Distances
#' 
#' @description Extracts sample size, per-community distance to the spatial median, and the median of those distances from beta dispersion calculated by `calc_betadisp` custom function. Assumes several specific characteristics of data structure so _should only be used on data returned by `calc_betadisp`_
#' 
#' @param betadisp (betadisper) beta dispersion object calculated by `calc_betadisp`. Can be `NULL`
#' @param df (dataframe-like) long-format dataframe of community comp. that was provided to `calc_betadisp`
#' @param floor (numeric) minimum number of replicates for which to return beta dispersion. Inclusive of provided value (e.g., `floor = 4` will return beta dispersion for n = 4 data)
#' @param group_col (character) name of column in 'df' containing groups (likely treatments)
#' @param taxa_col (character) name of column in 'df' containing taxonomic ID
#' @param abun_col (character) name of column in 'df' containing numeric abundance values. (e.g., species, functional group, etc.)
#' @param result_prefix (character) prefix to use when creating results columns. This argument is used to define the start of new columns containing results (end of columns determined inside of function)
#' 
#' @return (dataframe-like) data object without taxa/abundance information but with added columns for sample size and beta dispersion.
#' 
extract_dists <- function(betadisp = NULL, df = NULL, floor = 4, 
  group_col = NULL, taxa_col = NULL, abun_col = NULL, result_prefix = "result"){
  
  # Error if beta dispersion is provided but is not the right class
  if(is.null(betadisp) != TRUE && "betadisper" %in% class(betadisp) != TRUE)
    stop("'betadisp' must be either NULL or the object returned by `calc_betadisp`")
  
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
  if(abun_col %in% names(df) != TRUE)
    stop("'abun_col' must exactly match a column name in 'df'")
  
  # Identify all column names other than the specifically needed columns
  misc_cols <- setdiff(x = names(df), y = c(group_col, taxa_col, abun_col))
  
  # Create the first bit of the output data object
  beta_out <- df %>% 
    # Keep grouping column + all non-vital columns
    dplyr::select(dplyr::all_of(c(group_col, misc_cols))) %>% 
    # Drop non-unique rows (likely as many as there were species IDs)
    dplyr::distinct()
  
  # Identify number of replicates
  reps <- beta_out %>% 
    dplyr::group_by(dplyr::across(dplyr::all_of({{group_col}}))) %>% 
    dplyr::summarize(ct = dplyr::n(),
      .groups = "drop")
  
  # Extract beta dispersion _if_ it was calculated
  if(is.null(betadisp) != TRUE){
    
    # Identify median & community-specific distances
    beta_median <- purrr::map(.x = levels(betadisp$group),
      .f = ~ data.frame("groups" = .x,
        "median" = median(betadisp$distances[betadisp$group == .x]))) %>%
      purrr::list_rbind()
    beta_dists <- betadisp$distances
    
    # Otherwise, give back null values
  } else {
    beta_median <- data.frame("groups" = NA, "median" = NA)
    beta_dists <- NA
  }

  # Assemble some needed column names
  median_col <- paste0(result_prefix, ".betadisp.median")
  n_col <- paste0(result_prefix, ".n")

  # Median beta dispersion requires extra tweaks
  beta_median <- supportR::safe_rename(data = beta_median,
    bad_names = c("groups", "median"), good_names = c(group_col, median_col))
  
  # So does replicate counting
  beta_reps <- supportR::safe_rename(data = reps,
    bad_names = "ct", good_names = n_col)
  
  # Add critical information to output
  ## Number of replicates
  beta_out <- dplyr::left_join(x = beta_out, y = beta_reps,
    by = dplyr::join_by({{group_col}}))
  ## Per-community beta dispersion distance from median
  beta_out[[paste0(result_prefix, ".betadisp.site.dist")]] <- beta_dists
  ## Median beta dispersion
  beta_out <- dplyr::left_join(x = beta_out, y = beta_median,
    by = dplyr::join_by({{group_col}}))
  
  # Replace values below the relevant number of replicates with NA
  beta_final <- beta_out %>% 
    dplyr::mutate(dplyr::across(.cols = dplyr::contains("betadisp"),
      .fns = ~ ifelse(beta_out[[n_col]] < floor, yes = NA, no = .)))
  
  # Return that object
  return(beta_final)
  
} # Close function

# End ----
