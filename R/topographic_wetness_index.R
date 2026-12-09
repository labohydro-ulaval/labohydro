#' topographic_wetness_index
#'
#' @param drainage_area A `SpatRaster`. Drainage area, usually from flow accumulation.
#' @param slope A `SpatRaster`. Slope, in radians.
#' @param drainage_area_weight Numeric. Weight of the drainage area.
#' @param slope_weight Numeric. Weight of the slope.
#' @param slope_off Numeric. Offset added to the slope, in degrees, to avoid a division by
#'   zero on flat cells. Default `0.1`, as in the SAGA Wetness Index.
#' @param slope_min Numeric. Minimum slope, in degrees, applied after the offset.
#'   Default `0`, as in the SAGA Wetness Index.
#'
#' @returns
#' topographic wetness index
#' @export
#'
#' @examples
#' # no example
topographic_wetness_index <- function(drainage_area,
                                      slope,
                                      drainage_area_weight = 1,
                                      slope_weight = 1,
                                      slope_off = 0.1,
                                      slope_min = 0) {

  # Pente finale comme dans SAGA : pente + offset, avec un plancher
  slope <- max(slope + slope_off * pi / 180, slope_min * pi / 180)

  # Accumulation nulle : TWI indefini
  drainage_area[drainage_area <= 0] <- NA

  # Calcul du TWI
  twi <- log((drainage_area^drainage_area_weight) / (tan(slope)^slope_weight))

  # Pente nulle (sans offset) : TWI indefini
  twi[!is.finite(twi)] <- NA

  return(twi)

}
