# =============================================================================
# 02_permanova_analysis.R
# =============================================================================
library(vegan)
library(dplyr)
# =============================================================================

#' Run PERMANOVA for metabolite panel vs single outcome
run_permanova <- function(data, metabolite_cols, outcome_col, permutations = 999) {
  set.seed(1234)
  res <- adonis2(data[, metabolite_cols] ~ data[[outcome_col]], 
                 method = "euclidean", permutations = permutations)
  
  data.frame(Variable = outcome_col, R2 = res$R2[1], P = res$`Pr(>F)`[1])
}


#' Summarize PERMANOVA results with FDR correction
summarize_permanova <- function(results, group_col = NULL) {
  results <- results %>%
    group_by(across(all_of(group_col))) %>%
    mutate(
      q = p.adjust(P, method = "BH"),
      sig = ifelse(q < 0.05, "*", ""),
      R2_pct = R2 * 100
    ) %>%
    ungroup()
  
  return(results)
}