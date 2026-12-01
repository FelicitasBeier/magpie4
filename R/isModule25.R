#' @title isModule25
#' @description Checks whether a MAgPIE run used the irrigation module 25 (realization pot_irrig_may26)
#'              instead of the water modules 41 (area equipped for irrigation), 42 (water demand)
#'              and 43 (water availability).
#'              This function can be deprecated when modules 41, 42, 43 are deleted
#'              for long enough that backwards compatibility is no longer needed.
#'
#' @export
#'
#' @param gdx GDX file
#' @return TRUE if module 25 was active (p25_PIA exists only in pot_irrig_may26), FALSE otherwise
#' @author Felicitas Beier
#' @examples
#'
#'   \dontrun{
#'     isModule25(gdx)
#'   }
#'
isModule25 <- function(gdx) {
  return(!is.null(readGDX(gdx, "p25_PIA", react = "silent")))
}
