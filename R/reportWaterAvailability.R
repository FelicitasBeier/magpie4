#' @title reportWaterAvailability
#' @description reports water availability
#'
#' @export
#'
#' @param gdx GDX file
#' @param level aggregation level of returned data ("regglo" by default)
#' @return water availability as MAgPIE object Unit: see names
#' @author Felicitas Beier
#' @examples
#'
#'   \dontrun{
#'     x <- reportWaterAvailability(gdx)
#'   }
#'
#' @section Water availability variables:
#' Name | Unit | Meta
#' ---|---|---
#' Resources\|Water\|Availability\|Total\|Growing period | km3/yr | Water available for all sectors including environmental flows in the growing period (modules 41-43)
#' Resources\|Water\|Availability\|Agriculture | km3/yr | Annual water available for agricultural use (module 25)
#' Resources\|Water\|Availability\|Agriculture\|+\|Renewable | km3/yr | Annual renewable water available for agricultural use (module 25)
#' Resources\|Water\|Availability\|Agriculture\|+\|Non-renewable groundwater | km3/yr | Annual non-renewable groundwater available for agricultural use (module 25)
#' @md


reportWaterAvailability <- function(gdx, level = "regglo") {
  if (isModule25(gdx)) {
    sources     <- c("renewable", "non_renewable")
    x           <- waterAvailability(gdx, level = level, sources = sources, sum = FALSE, digits = 3)[, , sources]
    getNames(x) <- c("Resources|Water|Availability|Agriculture|+|Renewable (km3/yr)",
                     "Resources|Water|Availability|Agriculture|+|Non-renewable groundwater (km3/yr)")
    x <- mbind(setNames(dimSums(x, dim = 3), "Resources|Water|Availability|Agriculture (km3/yr)"), x)
  } else {
    x           <- water_avail(gdx, file = NULL, level = level, sources = NULL, sum = TRUE, digits = 3)
    getNames(x) <- "Resources|Water|Availability|Total|Growing period (km3/yr)"
  }
  return(x)
}
