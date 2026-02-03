# =============================================================================
# 03_linear_regression.R
# =============================================================================
library(plyr)
library(tidyverse)
library(broom)
# =============================================================================

#' Run linear regression with extracted results
model_covs <- list(
  "1" = "age + BMI + Gweek_v1 + factor(parity)",
  "2" = "age + BMI + Gweek_v1 + factor(parity) + energy + tMET",
  "3" = "age + BMI + Gweek_v1 + factor(parity) + energy + tMET + factor(smoke) + factor(alc) + factor(edu) + factor(income)"
)
output_linear <- expand.grid(outcome = otclist, exposure = unlist(explist), mod = names(model_covs), stringsAsFactors = FALSE) %>%
  rowwise() %>%
  do({
    row <- .
    fmu <- as.formula(paste(row$outcome, "~", row$exposure, "+", model_covs[[row$mod]]))
    fit <- lm(fmu, data = input_data)
    
    tidy(fit, conf.int = TRUE) %>%
      filter(term == row$exposure) %>%
      transmute(
        outcome = row$outcome,
        exposure = row$exposure,
        beta = estimate,
        se = std.error,
        p = p.value,
        LCI = conf.low,
        UCI = conf.high,
        n = nobs(fit),
        mod = row$mod,
        covar = model_covs[[row$mod]],
        method = "linear_reg"
      )
  }) %>%
  ungroup()

#' Apply FDR correction to regression results
group_by(group, mod) %>% 
  mutate(
    q = p.adjust(p, method = "BH"),
    sig_p = ifelse(p < 0.05, "*", NA),
    sig_q = ifelse(q < 0.05, "*", NA)
  ) %>%
  ungroup()

