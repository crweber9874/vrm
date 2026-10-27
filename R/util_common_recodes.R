#' Reverse-coded 5-point Likert scale
#'
#' Named numeric vector that reverses a 1-5 scale (1→5, 2→4, ..., 5→1).
#'
#' @format A named numeric vector of length 5.
#' @export
five_r <- c(
  "1" = 5, "2" = 4,
  "3" = 3, "4" = 2,
  "5" = 1
)

#' Normal-coded 5-point Likert scale
#'
#' Named numeric vector preserving a 1-5 scale (identity mapping).
#'
#' @format A named numeric vector of length 5.
#' @export
five_n <- c(
  "1" = 1, "2" = 2,
  "3" = 3, "4" = 4,
  "5" = 5
)

#' Reverse-coded 4-point Likert scale
#'
#' Named numeric vector that reverses a 1-4 scale (1→4, 2→3, 3→2, 4→1).
#'
#' @format A named numeric vector of length 4.
#' @export
four_r <- c(
  "1" = 4, "2" = 3,
  "3" = 2, "4" = 1
)

#' Normal-coded 4-point Likert scale
#'
#' Named numeric vector preserving a 1-4 scale (identity mapping).
#'
#' @format A named numeric vector of length 4.
#' @export
four_n <- c(
  "1" = 1, "2" = 2,
  "3" = 3, "4" = 4
)

#' Reverse-coded 5-point scale with middle swap
#'
#' Named numeric vector that reverses a 5-point scale and moves the
#' middle category (original 5 → 3, original 3 → 2).
#'
#' @format A named numeric vector of length 5.
#' @export
five_mr <- c(
  "1" = 5, "2" = 4,
  "5" = 3, "3" = 2,
  "4" = 1
)

#' Normal-coded 5-point scale with middle swap
#'
#' Named numeric vector that reorders a 5-point scale moving the
#' middle category (original 5 → 3, original 3 → 4).
#'
#' @format A named numeric vector of length 5.
#' @export
five_mn <- c(
  "1" = 1, "2" = 2,
  "5" = 3, "3" = 4,
  "4" = 5
)

#' Normal-coded 7-point scale
#'
#' Named numeric vector preserving a 1-7 scale (identity mapping).
#'
#' @format A named numeric vector of length 7.
#' @export
seven_n <- c(
  "1" = 1, "2" = 2, "3" = 3,
  "4" = 4, "5" = 5, "6" = 6,
  "7" = 7
)

#' Normal-coded 3-point scale
#'
#' Named numeric vector preserving a 1-3 scale (identity mapping).
#'
#' @format A named numeric vector of length 3.
#' @export
three_n <- c(
  "1" = 1, "2" = 2, "3" = 3
)

#' Binary recode (1=1, 2=0)
#'
#' Named numeric vector for recoding 1/2 survey responses to 1/0.
#'
#' @format A named numeric vector of length 2.
#' @export
binary_10 <- c("1" = 1, "2" = 0)

#' Binary recode reversed (1=0, 2=1)
#'
#' Named numeric vector for recoding 1/2 survey responses to 0/1.
#'
#' @format A named numeric vector of length 2.
#' @export
binary_01 <- c("1" = 0, "2" = 1)

#' Rescale Variable to 0-1 Range
#'
#' Rescales a numeric vector to the unit interval. By default the observed
#' minimum and maximum are used; supply `lo`/`hi` to rescale against the
#' theoretical scale bounds instead, which keeps scores comparable across
#' waves and samples.
#'
#' @param x A numeric vector.
#' @param na.rm Logical; should missing values be removed? Default is TRUE.
#' @param lo,hi Optional theoretical scale bounds. Default to the observed
#'   minimum and maximum of `x`.
#'
#' @return A numeric vector rescaled to \code{[0, 1]}. Returns `NA` with a
#'   warning when `lo == hi`.
#' @export
#'
#' @examples
#' zero_one(c(10, 20, 30, 40, 50))
#' # [1] 0.00 0.25 0.50 0.75 1.00
#' zero_one(c(2, 3, 4), lo = 1, hi = 5)
#' # [1] 0.25 0.50 0.75
#' @importFrom rlang %||%
zero_one <- function(x, na.rm = TRUE, lo = NULL, hi = NULL) {
  if (!is.numeric(x)) stop("`x` must be numeric.")
  lo <- lo %||% min(x, na.rm = na.rm)
  hi <- hi %||% max(x, na.rm = na.rm)
  if (!is.finite(lo) || !is.finite(hi)) return(rep(NA_real_, length(x)))
  if (hi < lo) stop("`hi` must be greater than `lo`.")
  if (hi == lo) {
    warning("`x` has no range (lo == hi); returning NA.")
    return(rep(NA_real_, length(x)))
  }
  if (any(x < lo | x > hi, na.rm = TRUE)) {
    warning("Some values of `x` fall outside [lo, hi].")
  }
  (x - lo) / (hi - lo)
}

#' Rescale to the unit interval (deprecated spelling)
#'
#' `zero.one()` is retained for backward compatibility with existing analysis
#' scripts. It delegates to [zero_one()], which is the preferred spelling; the
#' dotted name is easily mistaken for S3 dispatch on a `zero` generic.
#'
#' @param x A numeric vector.
#' @return A numeric vector rescaled to `[0, 1]`.
#' @seealso [zero_one()]
#' @section Deprecated:
#' Use [zero_one()] instead.
#' @export
zero.one <- function(x) {
  .Deprecated("zero_one", package = "vrm")
  zero_one(x, na.rm = TRUE)
}

#' Generational Cohort from Birth Year
#'
#' Assigns Pew Research Center generations (Dimock 2019, "Defining generations:
#' Where Millennials end and Generation Z begins"): Silent 1928-1945, Boomer
#' 1946-1964, Gen X 1965-1980, Millennial 1981-1996, Gen Z 1997-2012. Earlier
#' birth years are "Greatest"; later ones are `NA`.
#'
#' @param birthyr Numeric vector of birth years.
#' @return A factor ordered from oldest to youngest generation.
#' @export
#'
#' @examples
#' generation(c(1940, 1955, 1975, 1990, 2001))
generation <- function(birthyr) {
  if (!is.numeric(birthyr)) stop("`birthyr` must be numeric.")
  cut(birthyr, breaks = c(-Inf, 1927, 1945, 1964, 1980, 1996, 2012),
      labels = c("Greatest", "Silent", "Boomer", "Gen X", "Millennial", "Gen Z"))
}

#' Classify Interview Dates Relative to an Election
#'
#' Interviews on or before election day are "pre"; after election day but
#' before the race was called are "uncertain"; on or after the call date are
#' "post". The default `call_day` (the day after the election) yields no
#' uncertain period.
#'
#' @param date Interview dates (anything `as.Date()` accepts).
#' @param election_day Election date.
#' @param call_day Date the race was called.
#' @return A factor with levels `pre`, `uncertain`, `post`.
#' @export
#'
#' @examples
#' election_period(c("2020-11-02", "2020-11-05", "2020-11-08"),
#'                 election_day = "2020-11-03", call_day = "2020-11-07")
election_period <- function(date, election_day, call_day = as.Date(election_day) + 1) {
  date <- as.Date(date)
  election_day <- as.Date(election_day)
  call_day <- as.Date(call_day)
  if (length(election_day) != 1 || length(call_day) != 1)
    stop("`election_day` and `call_day` must be single dates.")
  if (call_day <= election_day) stop("`call_day` must be after `election_day`.")
  out <- ifelse(date <= election_day, "pre", ifelse(date < call_day, "uncertain", "post"))
  factor(out, levels = c("pre", "uncertain", "post"))
}
