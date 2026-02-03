# =============================================================================
# 01_data_preprocessing.R
# =============================================================================
# 
# This script contains functions for:
# - Arcsine square root transformation for percentage-based CGM metrics
# - Log transformation for metabolite data
# - Z-score standardization
# - Purine score calculation
#
# =============================================================================

#' Transform percentage-based CGM metrics using arcsine square root
transform_metrics <- function(data, cols, method = c("asin_sqrt", "log")) {
  method <- match.arg(method)
  
  data[cols] <- lapply(data[cols], function(x) {
    if (method == "asin_sqrt") return(asin(sqrt(x)))
    if (method == "log") return(log(x))
  })
  return(data)
}

#' Z-score standardization of specified columns
zscore_standardize <- function(data, cols) {
  data[cols] <- scale(data[cols])
  return(data)
}

#' Calculate direction-weighted purine score
calculate_purine_score <- function(data, metabolite_cols, directions = NULL) {
  if (is.null(directions)) directions <- rep(1, length(metabolite_cols))
  mat <- as.matrix(data[metabolite_cols])
  score <- rowSums(t(t(mat) * directions), na.rm = TRUE)
  return(score)
}

#' Categorize continuous variable into quartiles
categorize_quartiles <- function(x, labels = NULL) {
  if (is.null(labels)) labels <- paste0("Q", 1:4)
  
  cut(x, 
      breaks = quantile(x, probs = seq(0, 1, 0.25), na.rm = TRUE), 
      labels = labels, 
      include.lowest = TRUE)
}