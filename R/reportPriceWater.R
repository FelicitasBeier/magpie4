#' @title reportPriceWater
#' @description reports water prices
#'
#' @export
#'
#' @param gdx GDX file
#' @param level aggregation level of returned data ("regglo" by default)
#' @return water usage as MAgPIE object Unit: see names
#' @author Florian Humpenoeder
#' @examples
#' \dontrun{
#' x <- reportPriceWater(gdx)
#' }
#'
#' @section Water price variables:
#' Name | Unit | Meta
#' ---|---|---
#' Prices\|Water\|Agriculture | Index 2005=100 | Agricultural water price index (NA where the 2005 price is 0)
#' Prices\|Water\|Agriculture\|Shadow price | USD17MER/m3 | Shadow price of the agricultural water constraint
#' @md

#'
reportPriceWater <- function(gdx, level = "regglo") {
  # shadow price of the agricultural water constraint per cluster,
  # aggregated with the agricultural water withdrawal as weight
  price <- water_price(gdx, level = level, weight = "quantity", digits = 4)
  if (is.null(price)) {
    return(NULL)
  }
  # To Do: drop the index for module 25 (pot_irrig_may26): with few binding water constraints the 2005 price is
  #        often 0 or close to 0, so the index is NA or extreme; the shadow price is the meaningful variable
  index <- water_price(gdx, level = level, weight = "quantity",
                       index = TRUE, index_baseyear = 2005, digits = 2)
  getNames(index) <- "Prices|Water|Agriculture (Index 2005=100)"
  getNames(price) <- "Prices|Water|Agriculture|Shadow price (USD17MER/m3)"

  return(mbind(index, price))
}
