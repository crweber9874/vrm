#' CES sample, 2008-2024
#'
#' A simple random subsample of 6,000 respondents per even year (2008-2024)
#' from the Cumulative CES Common Content (CC0 licensed, so it can be shared
#' freely as an example dataset). Respondents are nested in counties within states, and
#' cross-classified by state and year, which makes it a natural testbed for
#' multilevel models with partial pooling (459 `state_year` clusters, n = 7 to 624).
#'
#' `faminc` refusals are `NA`, and a presidential "Undervote" is kept distinct
#' from not voting.
#'
#' Weighted Democratic two-party vote share in the subsample (2008/12/16/20/24:
#' 53.3, 53.1, 50.2, 52.1, 49.4) is within 1.1 points of certified results.
#'
#' @format A tibble with 54,000 rows and 24 columns:
#' \describe{
#'   \item{year}{Survey year (even years 2008-2024).}
#'   \item{case_id}{CES respondent id; unique within `year`.}
#'   \item{weight}{Year-specific survey weight (`weight`); mean 1 in the full year.}
#'   \item{president}{Sitting president during fieldwork (Bush, Obama, Trump, Biden).}
#'   \item{pres_party}{Party of the sitting president (dem, rep).}
#'   \item{state_year}{State-by-year cluster id, e.g. `"AZ_2020"`.}
#'   \item{state}{State USPS code (50 states + DC).}
#'   \item{region}{Census region derived from `state`.}
#'   \item{county_fips}{5-digit county FIPS, imputed by CES from ZIP code.}
#'   \item{age}{`year - birthyr`.}
#'   \item{gender}{male, female, other (`gender4` 3/4 from 2018 on).}
#'   \item{race}{white, black, hispanic, asian, native, other (from `race_h`).}
#'   \item{education}{Ordered: lths < hs < somecoll (incl. 2-year) < coll < postgrad.}
#'   \item{faminc}{Family income bracket, 1 (< $10k) to 12 ($150k+); refusals `NA`.}
#'   \item{marital}{married (incl. domestic partnership), separated, divorced, widowed, never.}
#'   \item{party_id7}{1 = Strong Democrat ... 7 = Strong Republican; "Not sure" `NA`.}
#'   \item{ideology5}{1 = Very liberal ... 5 = Very conservative; "Not sure" `NA`.}
#'   \item{vote_pres}{Reported presidential vote: dem, rep, other, undervote. `NA` if
#'     no post-election interview or did not vote.}
#'   \item{vote_pres_cycle}{Election year `vote_pres` refers to. In midterm years
#'     it is recalled vote from the previous presidential election.}
#'   \item{appr_pres}{Presidential approval, 1 = strongly disapprove ... 4 = strongly approve.}
#'   \item{econ_retro}{National economy over past year, 1 = much better ... 5 = much worse.}
#'   \item{relig_attend}{Religious attendance, 1 = never ... 6 = more than once a week.}
#'   \item{relig_imp}{Importance of religion, 1 = not at all ... 4 = very important.}
#'   \item{relig_tradition}{protestant, catholic, jewish, muslim, other, none.}
#' }
#'
#' @details Weights are calibrated to the full year sample; with a simple random
#'   subsample they remain valid up to sampling error. Pooling years with
#'   `weight` gives each year equal total weight.
#'
#' @source Kuriwaki, S. (2025). Cumulative CES Common Content (2006-2024),
#'   Harvard Dataverse, V11. \doi{10.7910/DVN/II2DB6}. License: CC0 1.0.
#'   Build script: `data-raw/ces_sample.R`.
#'
#' @examples
#' data(ces_sample)
#' \dontrun{
#' fit <- brms::brm(
#'   appr_pres ~ party_id7 * pres_party + (1 | state) + (1 | state_year),
#'   family = brms::cumulative("logit"), data = ces_sample
#' )
#' }
"ces_sample"
