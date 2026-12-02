## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>",
  eval = nzchar(Sys.getenv("COMPILE_VIG_CANPUMF"))
)

## ----setup, warning=FALSE-----------------------------------------------------
library(dplyr)
library(canpumf)
options(canpumf.cache_path = Sys.getenv("COMPILE_VIG_CANPUMF"))

## ----eval = FALSE-------------------------------------------------------------
# get_pumf("SFS", "2019") |> bsw_info()
# #> # A tibble: 1 x 7
# #>   source weight_col prefix bsw_table     temporary n_replicates size_mb
# #>   <chr>  <chr>      <chr>  <chr>         <lgl>            <int>   <dbl>
# #> 1 survey NA         BSW_   eng_EFAM_PUMF FALSE             1000    83.4

## -----------------------------------------------------------------------------
cis <- get_pumf("CIS", "2019")

cis_bsw <- cis |>
  add_bootstrap_weights(weight_col = "FWEIGHT", n_replicates = 200, seed = 42)

# 200 replicate columns CPBSW1 … CPBSW200 are now available
grep("^CPBSW", colnames(cis_bsw), value = TRUE) |> head()

## ----eval = FALSE-------------------------------------------------------------
# # once: store the weights
# close_pumf(cis)     # the read-only table opened above holds the database
# cis_rw <- get_pumf("CIS", "2019", read_only = FALSE)
# cis_rw |> add_bootstrap_weights(weight_col = "FWEIGHT", n_replicates = 200, seed = 42)
# close_pumf(cis_rw)
# 
# # from then on, in any session: the stored weights are found and joined
# cis_bsw <- get_pumf("CIS", "2019") |>
#   add_bootstrap_weights(weight_col = "FWEIGHT", n_replicates = 200)

## -----------------------------------------------------------------------------
bsw_info(cis_bsw)

## ----eval = FALSE-------------------------------------------------------------
# cis_bsw <- cis |>
#   add_bootstrap_weights(weight_col = "FWEIGHT", strata_cols = "PROV",
#                         n_replicates = 200, seed = 42)

## -----------------------------------------------------------------------------
est <- cis_bsw |>
  summarise(across(c(FWEIGHT, matches("^CPBSW[0-9]+$")), ~ sum(.x))) |>
  collect_pumf()

point_estimate      <- est$FWEIGHT
replicate_estimates <- est |> select(matches("^CPBSW[0-9]+$")) |> unlist()

# Bootstrap variance: mean squared deviation of the replicate estimates from
# the full-sample estimate; the standard error is its square root.
# Confidence intervals can be obtained by taking the appropriate quantiles.
confidence_interval <- quantile(replicate_estimates,c(0.025,0.975))
std_error <- sqrt(mean((replicate_estimates - point_estimate)^2))

c(estimate = point_estimate, se = std_error, conf=confidence_interval)

## ----eval = FALSE-------------------------------------------------------------
# # First 200 replicates …
# cis_bsw <- add_bootstrap_weights(cis, "FWEIGHT", n_replicates = 200, seed = 42)
# # … later, extend to 500: only CPBSW201 … CPBSW500 are generated.
# cis_bsw <- add_bootstrap_weights(cis, "FWEIGHT", n_replicates = 500, seed = 42)

## ----eval = FALSE-------------------------------------------------------------
# cis_bsw <- add_bootstrap_weights(cis, "FWEIGHT", n_replicates = 200,
#                                  seed = 42, overwrite = TRUE)

## ----eval = FALSE-------------------------------------------------------------
# tbl <- get_pumf("<series>", "<version>") |>
#   add_bootstrap_weights(weight_col = "<household_weight>", prefix = "HHBSW") |>
#   add_bootstrap_weights(weight_col = "<person_weight>",    prefix = "PPBSW")

## ----eval = FALSE-------------------------------------------------------------
# cis |>
#   filter(PROV == "Ontario") |>
#   label_pumf_columns() |>
#   add_bootstrap_weights(weight_col = "FWEIGHT", n_replicates = 200, seed = 42)
# #> the Ontario rows, with labelled columns and CPBSW1 ... CPBSW200

## ----eval = FALSE-------------------------------------------------------------
# bsw_info(cis_bsw)                      # the survey's own and the generated weights, replicate counts
# cis_clean <- remove_bootstrap_weights(cis_bsw, weight_col = "FWEIGHT")

