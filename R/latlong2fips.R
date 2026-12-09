#' Latitude-Longitude Coordinates to FIPS Geocode
#'
#' Converts latitude/longitude coordinates to 15-digit FIPS code. Communicates
#' with FCC API.
#'
#'
#' @param latitude Numeric. Latitude coordinate.
#' @param longitude Numeric. Longitude coordinate.
#' @param number Numeric. Usually part of a loop index counter
#' @return A data frame with columns \code{row_id} and \code{FIP} (the
#'   15-digit FIPS code). If the FCC API cannot be reached or returns no
#'   block, \code{FIP} is \code{NA} and a message explains why.
#' @author Loren Collingwood <lcollingwood@@unm.edu>
#' @references https://geo.fcc.gov/api/census/block/
#'
#' @export latlong2fips
latlong2fips <- function(latitude, longitude, number) {
  failed <- data.frame(row_id = number, FIP = NA_character_, stringsAsFactors = FALSE)
  if (!requireNamespace("RJSONIO", quietly = TRUE)) {
    message("latlong2fips() requires the RJSONIO package. Please install it and re-run.")
    return(failed)
  }
  message("Communicating with geo.fcc.gov...")
  url <- paste0(
    "https://geo.fcc.gov/api/census/block/find?latitude=", latitude,
    "&longitude=", longitude, "&showall=true&format=json"
  )
  # fail gracefully (message and NA) when the FCC API is unavailable
  json <- tryCatch(
    RJSONIO::fromJSON(url),
    error = function(e) NULL,
    warning = function(w) NULL
  )
  if (is.null(json)) {
    message("Could not reach the FCC API (geo.fcc.gov). Check your internet connection. Returning NA for row ", number, ".")
    return(failed)
  }
  if (is.null(json$Block$FIPS) || length(json$Block$FIPS) == 0) {
    message("Probably a bad latitude/longitude coordinate. Couldn't calculate.\nRow: ", number)
    return(failed)
  }
  if (!identical(json$status, "OK")) {
    number <- "CONVERGE-FAIL"
  }
  data.frame(
    row_id = number, FIP = as.character(json$Block[["FIPS"]]),
    stringsAsFactors = FALSE
  )
}
