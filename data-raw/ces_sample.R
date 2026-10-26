# Builds `ces_sample`: a random subsample of the CES cumulative file, which is
# CC0 licensed and so can be redistributed with the package.
#
# Source: Kuriwaki, S. (2025). Cumulative CES Common Content (2006-2024),
#   doi:10.7910/DVN/II2DB6, Harvard Dataverse, V11. License: CC0 1.0.
#   Codebook: guide_cumulative_2006-2024.pdf (2025-10-08).
# faminc "Prefer not to say"/"Skipped" are NA; a presidential "Undervote" is kept
# distinct from not voting.

library(dplyr)
library(haven)

ces_file <- Sys.getenv("CES_CUMULATIVE_RDS")
if (!nzchar(ces_file))
  stop("Set CES_CUMULATIVE_RDS to the path of cumulative_2006-2024.rds ",
       "(Harvard Dataverse, doi:10.7910/DVN/II2DB6).")
raw <- readRDS(ces_file)

years <- seq(2008L, 2024L, by = 2L)
n_per_year <- 6000

president <- tibble(
  year      = years,
  president = c("Bush", rep("Obama", 4), rep("Trump", 2), rep("Biden", 2)),
  pres_party = c("rep", rep("dem", 4), rep("rep", 2), rep("dem", 2))
)

full <- raw |>
  filter(year %in% years) |>
  mutate(across(where(is.labelled), zap_labels)) |>
  transmute(
    year        = as.integer(year),
    case_id     = as.character(case_id),
    weight      = as.numeric(weight),
    state       = as.character(st),
    county_fips = na_if(as.character(county_fips), ""),
    age         = year - as.integer(birthyr),
    gender      = case_when(
      coalesce(as.integer(gender4), as.integer(gender)) == 1 ~ "male",
      coalesce(as.integer(gender4), as.integer(gender)) == 2 ~ "female",
      coalesce(as.integer(gender4), as.integer(gender)) %in% 3:4 ~ "other"
    ),
    race = case_when(
      race_h == 1 ~ "white", race_h == 2 ~ "black", race_h == 3 ~ "hispanic",
      race_h == 4 ~ "asian", race_h == 5 ~ "native", race_h %in% 6:8 ~ "other"
    ),
    education = case_when(
      educ == 1 ~ "lths", educ == 2 ~ "hs", educ %in% 3:4 ~ "somecoll",
      educ == 5 ~ "coll", educ == 6 ~ "postgrad"
    ),
    faminc = if_else(as.integer(faminc) %in% 1:12, as.integer(faminc), NA_integer_),
    marital = case_when(
      marstat %in% c(1, 6) ~ "married", marstat == 2 ~ "separated",
      marstat == 3 ~ "divorced", marstat == 4 ~ "widowed", marstat == 5 ~ "never"
    ),
    party_id7 = if_else(pid7 %in% 1:7, as.integer(pid7), NA_integer_),
    ideology5 = if_else(as.integer(ideo5) %in% 1:5, as.integer(ideo5), NA_integer_),
    vote_pres = dplyr::case_match(
      as.character(voted_pres_party),
      "Democratic" ~ "dem", "Republican" ~ "rep",
      c("Third Party", "Other") ~ "other", "Undervote" ~ "undervote"
    ),
    vote_pres_cycle = as.integer(year - (year %% 4)),
    appr_pres     = if_else(approval_pres %in% 1:4, 5L - as.integer(approval_pres), NA_integer_),
    econ_retro    = if_else(economy_retro %in% 1:5, as.integer(economy_retro), NA_integer_),
    relig_attend  = if_else(relig_church %in% 1:6, 7L - as.integer(relig_church), NA_integer_),
    relig_imp     = 5L - as.integer(relig_imp),
    relig_tradition = case_when(
      religion == 1 ~ "protestant", religion == 2 ~ "catholic",
      religion == 5 ~ "jewish", religion == 6 ~ "muslim",
      religion %in% 9:11 ~ "none", religion %in% c(3, 4, 7, 8, 12) ~ "other"
    )
  ) |>
  left_join(president, by = "year")

stopifnot(
  !anyDuplicated(full[c("year", "case_id")]),
  all(full$state %in% c(state.abb, "DC")),
  all(full$age >= 17 & full$age <= 110, na.rm = TRUE)
)

set.seed(20261023)
ces_sample <- full |>
  group_by(year) |>
  slice_sample(n = n_per_year) |>
  ungroup() |>
  arrange(year, state, case_id) |>
  mutate(
    region    = factor(c(sub("North Central", "Midwest", as.character(state.region)), "South")[match(state, c(state.abb, "DC"))],
                       c("Northeast", "Midwest", "South", "West")),
    state     = factor(state),
    gender    = factor(gender, c("male", "female", "other")),
    race      = factor(race, c("white", "black", "hispanic", "asian", "native", "other")),
    education = factor(education, c("lths", "hs", "somecoll", "coll", "postgrad"), ordered = TRUE),
    marital   = factor(marital, c("married", "separated", "divorced", "widowed", "never")),
    vote_pres = factor(vote_pres, c("dem", "rep", "other", "undervote")),
    relig_tradition = factor(relig_tradition, c("protestant", "catholic", "jewish", "muslim", "other", "none")),
    president = factor(president, c("Bush", "Obama", "Trump", "Biden")),
    pres_party = factor(pres_party, c("dem", "rep")),
    state_year = factor(paste(state, year, sep = "_"))
  ) |>
  relocate(region, .after = state) |>
  relocate(president, pres_party, state_year, .after = weight)

usethis::use_data(ces_sample, overwrite = TRUE, compress = "xz")
