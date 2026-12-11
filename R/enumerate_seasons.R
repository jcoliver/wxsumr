#' Enumerate seasons in data frame
#'
#' @description \code{enumerate_seasons} categorizes rows by an annual season
#' defined by \code{start_*} and \code{end_*} parameters. The resulting object
#' includes a \code{season_year} column indicating which season the date is
#' considered part of. This is generally only used for internal data
#' processing by \code{summarize_*} functions.
#'
#' @param data         long-format data frame with weather data including a
#' column \code{date}; ideally the data object is the result of a call to
#' \code{\link{to_long}}
#' @param start_month  numeric starting month defining season (inclusive)
#' @param end_month    numeric ending month defining season (inclusive)
#' @param start_day    numeric day of starting month defining season
#' (inclusive); defaults to 15
#' @param end_day      numeric day of ending month defining season (inclusive);
#' defaults to \code{start_day}. If a day does not exist in the month for a
#' given year (e.g. 31 April), the last day of the month is used; see
#' \code{\link{season_year}}
#'
#' @return A copy of the passed \code{data} data frame with an additional
#' column, \code{season_year} indicating the year of the season that the
#' observation "belongs" to. For seasons that \emph{do not} cross the new year,
#' this is simply the year the observation was made. For seasons that \emph{do}
#' include the new year (e.g. a season starts in November and ends in the
#' subsequent March), \code{season_year} is defined as the year in which the
#' season starts. That is, for a season spanning November through March, the
#' value of \code{season_year} for observations in January, February, and March
#' is the prior year (e.g. \code{season_year} for an observation on 1983-02-01
#' for a season spanning November 1982 through March 1983 would be 1982).
#'
#' @examples
#' \dontrun{
#' # to_long and enumerate_seasons are internal functions, hence the triple-
#' colon (:::)
#' # enumerate_seasons expects long-formatted data
#' rain_long <- wxsumr:::to_long(data = rain_2yr)
#'
#' # enumerate seasons, defined by 30 November through 15 March
#' rain_seasons <- wxsumr:::enumerate_seasons(data = rain_long,
#'                                                    start_month = 11,
#'                                                    end_month = 3,
#'                                                    start_day = 30,
#'                                                    end_day = 15)
#' }
#'
#' @importFrom tidyr drop_na
enumerate_seasons <- function(data, start_month, end_month, start_day = 15,
                              end_day = start_day) {
  if (start_month < 1 | start_month > 12) {
    stop(paste0("Invalid start_month (", start_month, ") passed to enumerate_seasons. Must be integer between 1 and 12"))
  }
  if (end_month < 1 | end_month > 12) {
    stop(paste0("Invalid end_month (", end_month, ") passed to enumerate_seasons. Must be integer between 1 and 12"))
  }
  if (start_day < 1 | start_day > 31) {
    stop(paste0("Invalid start day (", start_day, ") passed to enumerate_seasons. Must be integer between 1 and 31"))
  }
  if (end_day < 1 | end_day > 31) {
    stop(paste0("Invalid end day (", end_day, ") passed to enumerate_seasons. Must be integer between 1 and 31"))
  }

  data$season_year <- season_year(x = data$date,
                                  start_month = start_month,
                                  end_month = end_month,
                                  start_day = start_day,
                                  end_day = end_day)

  data <- tidyr::drop_na(data = data, season_year)
  return(data)
}

#' Value for season year for observation
#'
#' @param x            vector of Date data
#' @param start_month  numeric starting month defining season (inclusive)
#' @param end_month    numeric ending month defining season (inclusive)
#' @param start_day    numeric day of starting month defining season
#' (inclusive); defaults to 15
#' @param end_day      numeric day of ending month defining season (inclusive);
#' defaults to \code{start_day}
#'
#' @return  integer vector of season year to which observation corresponds to.
#' For seasons that \emph{do not} cross the new year, this is simply the year
#' the observation was made. For seasons that \emph{do} include the new year
#' (e.g. a season starts in November and ends in the subsequent March),
#' \code{season_year} is defined as the year in which the season starts. That
#' is, for a season spanning November through March, the value of
#' \code{season_year} for observations in January, February, and March is the
#' prior year (e.g. \code{season_year} for an observation on 1983-02-01 for a
#' season spanning November 1982 through March 1983 would be 1982).
#'
#' @examples
#' \dontrun{
#' dates <- as.Date(x = c("1983-12-15", "1984-03-01", "1984-12-15", "1985-03-01"))
#' # identify season year, where season is defined as 30 November through
#' # 15 March
#' sy <- season_year(x = dates,
#'                   start_month = 11,
#'                   end_month = 3,
#'                   start_day = 30,
#'                   end_day = 15)
#' }
#'
#' @details If \code{start_day} or \code{end_day} does not exist in the
#' relevant month of a given year (e.g. 31 April, or 29 February in a non-leap
#' year), the last day of that month is used instead for that year. Missing
#' values in \code{x} result in \code{NA}.
#'
#' @importFrom lubridate year
season_year <- function(x, start_month, end_month, start_day = 15,
                        end_day = start_day) {
  # Will hold return value (sy = season year)
  sy <- rep(NA, length(x))

  # The year of observation in x
  obs_year <- lubridate::year(x)

  # Starting and ending dates based on x's year
  start_OBSY <- .season_boundary(years = obs_year, month = start_month,
                                 day = start_day)
  end_OBSY <- .season_boundary(years = obs_year, month = end_month,
                               day = end_day)

  # Logic for extracting season year depends on whether or not season includes
  # the new year. Using which() so missing values in x are never in season
  if (start_month > end_month) {
    # Season INCLUDES the new year

    # If x occurs after both start and end for year of observation, it is in
    # season and its season_year is just the year of the observation
    late <- which(x >= start_OBSY & x >= end_OBSY)
    sy[late] <- obs_year[late]

    # If x occurs before both start and end for the year of observation, it is
    # in season and its season_year is the year *prior* to the year of the
    # observation
    early <- which(x < start_OBSY & x <= end_OBSY)
    sy[early] <- obs_year[early] - 1
  } else {
    # Season EXCLUDES the new year

    # If observation is after start in year of observation and before end in
    # year of observation, it is in season and season_year is the year of the
    # observation
    within <- which(x >= start_OBSY & x <= end_OBSY)
    sy[within] <- obs_year[within]
  }
  return(sy)
}

#' Date of a season boundary in each year
#'
#' @description Builds the date of a season boundary (start or end) for each
#' value of \code{years}. If \code{day} does not exist in \code{month} for a
#' given year (e.g. 31 April, or 29 February in a non-leap year), the last day
#' of \code{month} in that year is used instead.
#'
#' @param years numeric vector of years
#' @param month numeric month of the boundary
#' @param day   numeric day of the boundary
#'
#' @return vector of class \code{Date}, the same length as \code{years};
#' \code{NA} where \code{years} is \code{NA}
#'
#' @keywords internal
#' @importFrom lubridate make_date days_in_month
.season_boundary <- function(years, month, day) {
  # Only compute once per unique year, as years is often very long
  unique_years <- unique(years)
  first_of_month <- lubridate::make_date(year = unique_years, month = month,
                                         day = 1)
  last_day <- lubridate::days_in_month(first_of_month)
  boundary <- lubridate::make_date(year = unique_years, month = month,
                                   day = pmin(day, last_day))
  return(boundary[match(years, unique_years)])
}
