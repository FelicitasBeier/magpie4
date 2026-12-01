#' @title waterUsage
#' @description Water usage (withdrawal or consumption) of crops, livestock and sectors.
#'              Runs with module 25 (see \code{\link{isModule25}}): calculated from module 25 objects.
#'              Runs with modules 41-43: \code{\link{water_usage}} is returned unchanged.
#'
#' @export
#'
#' @param gdx    GDX file
#' @param file   a file name the output should be written to using write.magpie
#' @param level  spatial level of aggregation: "grid" (grid-cell) "cell" (cellular),
#'               "reg" (regional), "glo" (global), "regglo" (regional and global) or
#'               any other aggregation level defined in gdxAggregate
#' @param users  NULL (all users), "sectors", "kcr", "kli" or a vector of single users.
#'               Module 25 sectors: "agriculture" and "nonagriculture" (non-agricultural use
#'               without sector split: demand minus unmet demand)
#' @param sum    TRUE: sum over the selected users
#' @param seasonality "total" (entire year) or "grper" (growing period; only for runs with modules 41-43,
#'               see \code{\link{water_usage}}). Runs with module 25: only annual values; other
#'               settings return annual values with a warning
#' @param abstractiontype "withdrawal" or "consumption"
#' @param digits integer. For rounding of the return values
#'
#' @return A MAgPIE object containing the water usage (km^3/yr)
#' @author Felicitas Beier
#' @examples
#'
#'   \dontrun{
#'     x <- waterUsage(gdx)
#'   }
#'
waterUsage <- function(gdx, file = NULL, level = "reg", users = NULL,
                       sum = FALSE, seasonality = "total", abstractiontype = "withdrawal",
                       digits = 4) {

  if (!isModule25(gdx)) {
    return(water_usage(gdx = gdx, file = file, level = level, users = users, sum = sum,
                       seasonality = seasonality, abstractiontype = abstractiontype, digits = digits))
  }

  if (seasonality != "total") {
    warning("waterUsage: seasonality = \"", seasonality, "\" is not available for runs with module 25. ",
            "Annual water usage (seasonality = \"total\") is returned.")
  }

  kcr <- readGDX(gdx, "kcr")
  kli <- readGDX(gdx, "kli")
  groups <- list(sectors = c("agriculture", "nonagriculture"), kcr = kcr, kli = kli)

  if (is.null(users)) {
    users <- unlist(groups, use.names = FALSE)
  } else {
    users <- unlist(lapply(users, function(u) if (u %in% names(groups)) groups[[u]] else u), use.names = FALSE)
  }
  bad <- setdiff(users, unlist(groups))
  if (length(bad) > 0) {
    stop("The following elements of users are not water users: ", paste(bad, collapse = ", "))
  }

  t   <- readGDX(gdx, "t")
  # withdrawal per ha (kcr) or per ton (kli) (m^3 per yr)
  req <- readGDX(gdx, "i25_wat_req_k")[, t, ]

  # cellular water usage (mio. m^3 per yr)
  out <- list()
  if (any(c(kcr, "agriculture") %in% users)) {
    if (abstractiontype == "consumption") {
      stop("Crop water consumption is not available in this gdx (module 25 provides withdrawals only)")
    }
    area    <- collapseNames(croparea(gdx, level = "cell", products = kcr,
                                      product_aggr = FALSE, water_aggr = FALSE)[, , "irrigated"])
    out$kcr <- area * req[, , kcr]
  }
  if (any(c(kli, "agriculture") %in% users)) {
    prod    <- collapseNames(readGDX(gdx, "ov_prod", select = list(type = "level"))[, , kli])
    out$kli <- prod * req[, , kli]
    if (abstractiontype == "consumption") {
      # According to Wisser et al. (2024), 80% of livestock drinking water withdrawal is consumptive.
      out$kli <- out$kli * 0.8
    }
  }
  if ("agriculture" %in% users) {
    out$agriculture <- setNames(dimSums(out$kcr, dim = 3) + dimSums(out$kli, dim = 3), "agriculture")
  }
  if ("nonagriculture" %in% users) {
    nonag <- readGDX(gdx, "i25_wat_nonag")[, t, abstractiontype]
    out$nonagriculture <- setNames(collapseNames(nonag[, , "demand"] - nonag[, , "unmet"]), "nonagriculture")
  }

  x <- mbind(out)[, , users]
  if (sum && length(users) > 1) {
    x <- dimSums(x, dim = 3)
  }

  x <- gdxAggregate(gdx = gdx, x = x, weight = "land", types = "crop", to = level, absolute = TRUE)

  # from mio. m^3 to km^3
  x <- round(x / 1000, digits)
  out(x, file)
}
