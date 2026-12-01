#' @title waterAvailability
#' @description Water availability by source.
#'              Runs with module 25 (see \code{\link{isModule25}}): annual water available for agriculture
#'              (non-agricultural use and environmental flow protection of the water scenario already
#'              subtracted in mrwater), sources "renewable" and "non_renewable" (fossil groundwater).
#'              Runs with modules 41-43: \code{\link{water_avail}} is returned unchanged.
#'
#' @export
#'
#' @param gdx     GDX file
#' @param file    a file name the output should be written to using write.magpie
#' @param level   spatial level of aggregation: "cell" (cellular),
#'                "reg" (regional), "glo" (global), "regglo" (regional and global)
#'                or any other aggregation level defined in gdxAggregate
#' @param sources Vector of water sources that shall be obtained. NULL for all sources
#' @param sum     Sum the contribution of different sources (TRUE) or display them individually (FALSE)
#' @param digits  integer. For rounding of the return values
#'
#' @return A MAgPIE object containing the available water (km^3/yr)
#' @author Felicitas Beier
#' @examples
#'
#'   \dontrun{
#'     x <- waterAvailability(gdx)
#'   }
#'
waterAvailability <- function(gdx, file = NULL, level = "reg",
                              sources = NULL, sum = TRUE, digits = 4) {

  if (!isModule25(gdx)) {
    return(water_avail(gdx = gdx, file = file, level = level, sources = sources, sum = sum, digits = digits))
  }

  x <- readGDX(gdx, "ov25_watavail", select = list(type = "level"))
  if (!is.null(sources)) {
    x <- x[, , sources]
  }
  if (sum) {
    x <- dimSums(x, dim = 3)
  }

  if (level == "grid") {
    stop("Disaggregation of water availability to grid cell level is not implemented.")
  }
  x <- gdxAggregate(gdx, x, to = level, absolute = TRUE, weight = NULL)

  # from mio. m^3 to km^3
  x <- round(x / 1000, digits)
  out(x, file)
}
