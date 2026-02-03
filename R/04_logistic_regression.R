# =============================================================================
# 04_logistic_regression.R
# Logistic Regression for Binary Outcomes (PTB, GDM)
# =============================================================================
library(plyr)
library(tidyverse)
library(broom)
# =============================================================================
model_covs <- list(
  "1" = "age + BMI + Gweek_v1 + factor(parity) + kid_sex",
  "2" = "age + BMI + Gweek_v1 + factor(parity)"
)
output_logistic <- expand.grid(
  outcome = otclist, 
  exposure = unlist(explist), 
  mod = names(model_covs), 
  stringsAsFactors = FALSE
) %>%
  rowwise() %>%
  do({
    row <- .
    fmu <- as.formula(paste(row$outcome, "~", row$exposure, "+", model_covs[[row$mod]]))
    
    fit <- glm(fmu, data = input_data, family = "binomial")
    
    tidy(fit, conf.int = TRUE, exponentiate = TRUE) %>%
      filter(term == row$exposure) %>%
      transmute(
        outcome  = row$outcome,
        exposure = row$exposure,
        OR       = estimate,
        se       = std.error, 
        p        = p.value,
        LCI      = conf.low,
        UCI      = conf.high,
        n        = nobs(fit),
        mod      = row$mod,
        covar    = model_covs[[row$mod]]
      )
  }) %>%
  ungroup() %>%
  distinct(outcome, exposure, mod, .keep_all = TRUE)

output_logistic <- output_logistic %>%
  mutate(sig_p = ifelse(p < 0.05, "*", NA))
p.adjust(output_logistic$p, method = "BH")