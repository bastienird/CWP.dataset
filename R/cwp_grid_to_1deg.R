#' 1 degree squares of CWP 5 degree square codes
#'
#' A CWP 5 degree square code (7 digits starting with 6: size, quadrant,
#' latitude on 2 digits, longitude on 3 digits, those of the corner nearest
#' to the point 0, 0) covers 25 CWP 1 degree squares. This function lists
#' them, for example to share the values of a 5 degree square between its
#' 1 degree squares. It is the opposite of [cwp_grid_to_5deg()] and needs no
#' database.
#'
#' The 1 degree squares on land are listed too: keep the ones you want with a
#' list of codes, for example the squares at sea of the CWP grid of FAO
#' (column `ON_LAND_P` of `cl_areal_grid`).
#'
#' @param code Character vector of CWP 5 degree square codes. Any other code
#'   (1 degree square, irregular area, `NA`) is an error.
#' @return A data frame with one row per distinct code and 1 degree square:
#'   `code_5deg` and `code_1deg`.
#' @examples
#' squares <- cwp_grid_to_1deg("6205170")
#' nrow(squares)
#' head(squares)
#'
#' # Share a value equally between the 1 degree squares
#' d <- data.frame(geographic_identifier = "6205170", measurement_value = 100)
#' d <- merge(d, squares, by.x = "geographic_identifier", by.y = "code_5deg")
#' d$measurement_value <- d$measurement_value / nrow(squares)
#' @export
cwp_grid_to_1deg <- function(code) {
  code <- unique(as.character(code))
  if (length(code) == 0) {
    return(data.frame(code_5deg = character(0), code_1deg = character(0)))
  }
  lat <- suppressWarnings(as.integer(substr(code, 3, 4)))
  lon <- suppressWarnings(as.integer(substr(code, 5, 7)))
  ok <- grepl("^6[1-4][0-9]{5}$", code) & lat %% 5 == 0 & lon %% 5 == 0 &
    lat < 90 & lon < 180
  if (!all(ok)) {
    bad <- code[!ok]
    if (length(bad) > 10) bad <- c(bad[1:10], "...")
    stop("Not CWP 5 degree square codes: ", paste(bad, collapse = ", "),
      call. = FALSE
    )
  }
  i <- rep(seq_along(code), each = 25)
  data.frame(
    code_5deg = code[i],
    code_1deg = paste0(
      "5", substr(code[i], 2, 2),
      sprintf("%02d", lat[i] + rep(0:4, each = 5)),
      sprintf("%03d", lon[i] + rep(0:4, times = 5))
    ),
    stringsAsFactors = FALSE
  )
}
