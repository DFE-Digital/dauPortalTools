#' Parse a single value to Date
#'
#' Attempts to coerce a single value to `Date`, accepting `Date`, `POSIXt`, and
#' character strings in common ISO and UK formats. Returns `NA` Date on failure.
#'
#' @param x A length-1 value to parse.
#' @return A `Date` scalar (possibly `NA`).
#' @examples
#' to_date("2024-12-31"); to_date("31/12/2024 23:59:59"); to_date(Sys.time())
#' @seealso [as_Date_vec()]
#' @export
to_date <- function(x) {
  if (inherits(x, "Date")) {
    return(x)
  }

  if (inherits(x, c("POSIXct", "POSIXlt"))) {
    return(as.Date(x, tz = "UTC"))
  }

  # try common formats
  if (is.character(x)) {
    # ISO date
    d <- suppressWarnings(as.Date(x, format = "%Y-%m-%d"))
    if (!is.na(d)) {
      return(d)
    }

    # ISO datetime
    dt <- suppressWarnings(as.POSIXct(
      x,
      format = "%Y-%m-%d %H:%M:%S",
      tz = "UTC"
    ))
    if (!is.na(dt)) {
      return(as.Date(dt, tz = "UTC"))
    }

    # UK date
    d <- suppressWarnings(as.Date(x, format = "%d/%m/%Y"))
    if (!is.na(d)) {
      return(d)
    }

    # UK datetime
    dt <- suppressWarnings(as.POSIXct(
      x,
      format = "%d/%m/%Y %H:%M:%S",
      tz = "UTC"
    ))
    if (!is.na(dt)) {
      return(as.Date(dt, tz = "UTC"))
    }

    d <- suppressWarnings(as.Date(x))
    if (!is.na(d)) return(d)
  }

  as.Date(NA)
}


#' Combine GOV date inputs back into Date
#'
#' Reads day/month/year inputs and returns a Date or NA
#' @param field Field base name
#' @param input Shiny input object
#' @return Date or NA
#' @export

input_to_date <- function(field, input) {
  day <- input[[paste0(field, "_day")]]
  month <- input[[paste0(field, "_month")]]
  year <- input[[paste0(field, "_year")]]

  is_empty <- function(x, placeholder) {
    is.null(x) || length(x) == 0 || x == "" || x == placeholder
  }

  if (is_empty(day, "DD") || is_empty(month, "MMM") || is_empty(year, "YYYY")) {
    return(NA)
  }

  month_num <- match(month, month.abb)
  if (is.na(month_num)) {
    return(NA)
  }

  res <- tryCatch(
    {
      d <- as.Date(sprintf(
        "%04d-%02d-%02d",
        as.integer(year),
        month_num,
        as.integer(day)
      ))
      if (is.na(d)) NA else d
    },
    error = function(e) NA
  )

  return(res)
}

#' Vectorized conversion to Date with multiple common formats
#'
#' Attempts to convert various inputs (`Date`, `POSIXt`, `character`, `factor`)
#' to `Date`. Supports ISO (`YYYY-mm-dd`), ISO datetime, UK (`dd/mm/YYYY`),
#' and UK datetime formats, with fallbacks.
#'
#' @param x A vector of dates in mixed classes or formats.
#' @return A `Date` vector of the same length as `x`, with `NA` where parsing failed.
#' @examples
#' as_Date_vec(c("2024-01-01", "01/02/2024 12:00:00"))
#' as_Date_vec(Sys.time())
#' @seealso [as.Date()], [as.POSIXct()]
#' @export
as_Date_vec <- function(x) {
  if (inherits(x, "Date")) {
    return(x)
  }

  if (is.factor(x)) {
    x <- as.character(x)
  }

  if (inherits(x, c("POSIXct", "POSIXlt"))) {
    return(as.Date(x, tz = "UTC"))
  }

  if (is.character(x)) {
    out <- rep(as.Date(NA), length(x))
    formats <- c(
      "%Y-%m-%d %H:%M:%S",
      "%Y-%m-%d",
      "%d/%m/%Y %H:%M:%S",
      "%d/%m/%Y"
    )

    for (fmt in formats) {
      still_na <- is.na(out) & !is.na(x) & nzchar(trimws(x))
      if (!any(still_na)) {
        break
      }
      parsed <- suppressWarnings(
        as.POSIXct(x[still_na], format = fmt, tz = "UTC", optional = TRUE)
      )
      out[still_na] <- as.Date(parsed, tz = "UTC")
    }

    still_na <- is.na(out) & !is.na(x) & nzchar(trimws(x))
    if (any(still_na)) {
      out[still_na] <- suppressWarnings(as.Date(x[still_na], optional = TRUE))
    }

    return(out)
  }

  rep(as.Date(NA), length(x))
}
