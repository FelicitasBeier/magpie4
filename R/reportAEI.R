#' @title reportAEI
#' @description reports Area equipped for Irrigation
#'
#' @export
#'
#' @param gdx GDX file
#' @param level aggregation level of returned data ("regglo" by default)
#' @return Area equipped for Irrigation as MAgPIE object. Unit: see names
#' @author Stephen Wirth
#' @examples
#'
#'   \dontrun{
#'     x <- reportAEI(gdx)
#'   }
#'
#' @section Area equipped for irrigation variables:
#' Name | Unit | Meta
#' ---|---|---
#' Resources\|Land Cover\|Cropland\|Area equipped for irrigation | million ha | Cropland area equipped with irrigation infrastructure
#' Resources\|Land Cover\|Cropland\|Area equipped for irrigation\|Expansion | million ha/yr | Annual newly equipped area
#' Resources\|Land Cover\|Cropland\|Area equipped for irrigation\|Maintenance | million ha/yr | Annual depreciated area that is maintained
#' Resources\|Land Cover\|Cropland\|Potentially irrigated area | million ha | Area that can be irrigated given land and water availability from mrwater
#' @md
reportAEI <- function(gdx, level = "regglo") {

  # read in area equipped for irrigation from MAgPIE
  out <- water_AEI(gdx = gdx, level = level)
  getNames(out) <- paste("Resources|Land Cover|Cropland|Area equipped for irrigation", "(million ha)", sep = " ")

  if (isModule25(gdx)) {
    # AEI expansion and maintenance per time step converted to annual values
    years <- collapseNames(m_yeardiff(gdx))
    flows <- mbind(
      setNames(readGDX(gdx, "ov25_AEI_expansion", select = list(type = "level")),
               "Resources|Land Cover|Cropland|Area equipped for irrigation|Expansion (million ha/yr)"),
      setNames(readGDX(gdx, "ov25_AEI_maintenance", select = list(type = "level")),
               "Resources|Land Cover|Cropland|Area equipped for irrigation|Maintenance (million ha/yr)")
    )
    flows <- flows / years[, getYears(flows), ]
    # read in potentially irrigated area from MAgPIE
    pia <- setNames(readGDX(gdx, "p25_PIA")[, readGDX(gdx, "t"), ],
                    "Resources|Land Cover|Cropland|Potentially irrigated area (million ha)")
    out <- mbind(out, superAggregateX(mbind(flows, pia), aggr_type = "sum", level = level))
  }
  return(out)
}