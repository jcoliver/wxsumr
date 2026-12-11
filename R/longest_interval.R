#' Longest interval of consecutive values meeting a threshold criterion
#'
#' @description Determines the longest interval of consecutive values (e.g.
#' days) that meet a criterion defined by a threshold. Values of \code{x} are
#' compared to \code{threshold}, and the comparison used is determined by
#' \code{direction} and \code{inclusive}:
#' \tabular{lll}{
#'   \code{direction} \tab \code{inclusive} \tab criterion \cr
#'   \code{"less"}    \tab \code{FALSE} \tab \code{x < threshold}  \cr
#'   \code{"less"}    \tab \code{TRUE}  \tab \code{x <= threshold} \cr
#'   \code{"greater"} \tab \code{FALSE} \tab \code{x > threshold}  \cr
#'   \code{"greater"} \tab \code{TRUE}  \tab \code{x >= threshold}
#' }
#' For example, with rainfall data, \code{direction = "less"} identifies dry
#' days (rainfall below \code{threshold}); with temperature data,
#' \code{direction = "greater"} identifies hot days (temperature above
#' \code{threshold}).
#'
#' @details Missing values are not simply removed for purpose of calculation.
#' If \code{x} includes \code{NA} values and \code{na_rm = FALSE}, \code{NA} is
#' returned. However, when \code{x} includes \code{NA} values and
#' \code{na_rm = TRUE}, special consideration is required. In contrast with
#' other methods, \code{NA} cannot be dropped without significant implications
#' on calculations. Consider a vector of \code{c(0, 0, NA, 0)} with
#' \code{threshold = 1} and \code{direction = "less"}. If \code{NA} values are
#' removed, the vector reduces to \code{c(0, 0, 0)} and the longest
#' consecutive stretch of values meeting the criterion becomes 3. This is not
#' an accurate representation of the data. Instead, when \code{na_rm = TRUE},
#' missing values are treated as values that do \emph{not} meet the criterion.
#' In the example above, this results in the longest interval being 2. This
#' provides a more accurate representation of intervals based on non-missing
#' data. If all values of \code{x} are \code{NA}, \code{NA} is returned
#' regardless of the value of \code{na_rm}.
#'
#' @param x         numeric vector of measurements (e.g. daily rainfall or
#' daily temperature)
#' @param threshold numeric value of length 1 that values of \code{x} are
#' compared to
#' @param direction character indicating whether values of \code{x} meet the
#' criterion when they are less than (\code{"less"}, the default) or greater
#' than (\code{"greater"}) \code{threshold}
#' @param inclusive logical indicating whether values equal to
#' \code{threshold} meet the criterion; by default, \code{inclusive = FALSE},
#' only values strictly less than (or greater than) \code{threshold} meet the
#' criterion
#' @param period    period to measure longest interval; see \code{value}
#' @param na_rm     logical indicating treatment of \code{NA} values; by
#' default, \code{na_rm = TRUE}, \code{NA} values are treated as values that
#' do not meet the criterion (see details). If set to \code{FALSE}, any
#' \code{NA} values in \code{x} will result in a return value of \code{NA}
#'
#' @return numeric vector of length 1 with the number of consecutive values in
#' \code{x} that meet the criterion; value returned is determined by value of
#' \code{period}:
#' \describe{
#'   \item{start}{number of consecutive values at the beginning of \code{x}
#'   that meet the criterion; if the first value does not meet the criterion,
#'   the returned value will be zero}
#'   \item{mid}{longest stretch of consecutive values meeting the criterion
#'   that is contained within \code{x}, i.e. that includes neither the first
#'   nor the last value of \code{x}; if there is no such stretch (e.g. every
#'   value meets the criterion), the returned value will be zero}
#'   \item{end}{number of consecutive values at the end of \code{x} that meet
#'   the criterion; if the last value does not meet the criterion, the
#'   returned value will be zero}
#' }
#'
#' @examples
#' \dontrun{
#'   # Rainfall: consecutive dry days, where a dry day has less than 1 unit of
#'   # rain
#'   rain <- c(0, 2, 3, 0, 0, 2, 0, 3, 0, 0, 0)
#'   # Longest dry interval at the end of season
#'   wxsumr:::longest_interval(x = rain, threshold = 1, direction = "less",
#'                             period = "end")
#'   # 3
#'
#'   # Longest dry interval in middle of season
#'   wxsumr:::longest_interval(x = rain, threshold = 1, direction = "less",
#'                             period = "mid")
#'   # 2
#'
#'   # Longest dry interval at start of season, considering days with rain of 2
#'   # or lower (unitless) as dry days
#'   wxsumr:::longest_interval(x = rain, threshold = 2, direction = "less",
#'                             inclusive = TRUE, period = "start")
#'   # 2
#'
#'   # Temperature: daily maximum temperatures (degrees C)
#'   tmax <- c(-1, 0, 2, 31, 33, 29, 30, 32, 34, 35, 28, 25)
#'   # Longest hot spell (days above 30) contained within the season
#'   wxsumr:::longest_interval(x = tmax, threshold = 30, direction = "greater",
#'                             period = "mid")
#'   # 3
#'
#'   # Same, but counting days of exactly 30 as hot
#'   wxsumr:::longest_interval(x = tmax, threshold = 30, direction = "greater",
#'                             inclusive = TRUE, period = "mid")
#'   # 4
#'
#'   # Number of freezing days (0 or below) at the start of the season
#'   wxsumr:::longest_interval(x = tmax, threshold = 0, direction = "less",
#'                             inclusive = TRUE, period = "start")
#'   # 2
#' }
#' @importFrom stringr str_split str_c str_sub
longest_interval <- function(x, threshold, direction = c("less", "greater"),
                             inclusive = FALSE,
                             period = c("start", "mid", "end"),
                             na_rm = TRUE) {
  direction <- match.arg(direction)
  period <- match.arg(period)

  if (!is.numeric(threshold) || length(threshold) != 1 || is.na(threshold)) {
    stop("threshold must be a single, non-missing numeric value")
  }
  if (!is.logical(inclusive) || length(inclusive) != 1 || is.na(inclusive)) {
    stop("inclusive must be a single logical value (TRUE or FALSE)")
  }
  if (!is.logical(na_rm) || length(na_rm) != 1 || is.na(na_rm)) {
    stop("na_rm must be a single logical value (TRUE or FALSE)")
  }
  if (!is.numeric(x) && !all(is.na(x))) {
    stop("x must be a numeric vector")
  }

  if (length(x) == 0) {
    return(NA)
  }

  # Logical vector indicating whether each value meets the criterion
  meets <- switch(direction,
                  less = if (inclusive) x <= threshold else x < threshold,
                  greater = if (inclusive) x >= threshold else x > threshold)

  # Vector of 0s and 1s, where 0s are values that meet the criterion and 1s
  # are values that do not
  binary <- as.integer(!meets)

  # If all values are NA, return NA
  if (all(is.na(binary))) {
    return(NA)
  }

  # For the purposes of this calculation, if na_rm is TRUE, we need to
  # eliminate NA values from the binary vector, but we cannot simply drop
  # them. That is, if we did, c(0, 0, NA, 0) becomes c(0, 0, 0). These two
  # resultant vectors have very different interpretations of the duration of
  # the longest intervals. Instead, and for these purposes only, we replace NA
  # values with a "1" which only indicates that the value did not meet the
  # criterion
  if (na_rm) {
    binary[is.na(binary)] <- 1
  } else if (any(is.na(binary))) {
    return(NA)
  }

  # A string that is a concatenation of 0s and 1s, where 0s are values that
  # meet the criterion and 1s are values that do not
  run_string <- stringr::str_c(binary, collapse = "")

  # Split the string into a vector using 1 as delimiter; results in vector that
  # has empty character strings (previously had values of 1) and strings of
  # some number of consecutive 0s. Using stringr::str_split instead of
  # base::strsplit due to latter's undesired treatment of matches in final
  # position of string.
  # I don't know who developed this approach for the original STATA
  # implementation, but it kinda blew me away.
  run_split <- unlist(stringr::str_split(string = run_string, pattern = "1"))

  longest <- 0
  if (period == "start") {
    # Only return non-zero value for longest at start if first value met the
    # criterion
    if (stringr::str_sub(string = run_string, start = 1, end = 1) == "0") {
      longest <- nchar(run_split)[1]
    }
  } else if (period == "mid") {
    # Only consider runs that include neither the first nor the last value. If
    # every value met (or failed) the criterion, or if x consisted of a single
    # stretch of values that met the criterion and a single stretch that did
    # not, there are no interior runs and the returned value is 0
    if (length(run_split) > 2) {
      longest <- max(nchar(run_split[-c(1, length(run_split))]))
    }
  } else if (period == "end") {
    # Only return non-zero value for longest at end if last value met the
    # criterion
    if (stringr::str_sub(string = run_string, start = nchar(run_string),
                         end = nchar(run_string)) == "0") {
      longest <- nchar(run_split)[length(run_split)]
    }
  }

  return(longest)
}
