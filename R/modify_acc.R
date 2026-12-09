#' modify_acc
#'
#' @param facc A `SpatRaster`. Flow accumulation.
#' @param m_slope A `SpatRaster`. Modified slope, from [modify_slope()].
#' @param smooth Logical. If `TRUE`, apply the final smoothing of the SAGA Wetness Index:
#'   a 3 x 3 mean wherever the window holds at least one cell changed by the propagation.
#'   Use `FALSE` to keep the propagated flow accumulation only. Default `TRUE`.
#'
#' @returns
#' modified flow accumulation
#' @export
#'
#' @examples
#' # no example
modify_acc <- function(facc,
                       m_slope,
                       smooth = TRUE){

  facc_original <- facc

  n_changes <- 1
  iteration <- 0

  # Tant que la superficie a modifier n'est pas nulle, les iterations continuent
  while(n_changes > 0){

    iteration <- iteration + 1

    # terra::plot(facc) # Juste necessaire pour la validation que tout es ok

    # Permet d'aller chercher pour chaque cellule l'accumulation de flux max voisine
    facc_max <- terra::focal(facc, w = 3, fun = "max", na.rm = TRUE, na.policy = "omit", expand = TRUE)

    # Multiplie l'accumulation de flux max voisine par la pente modifiee
    facc_max_mod <- facc_max*m_slope

    # Selectionne l'accumulation de flux max entre celle originale et celle multipliee par la pente modifiee
    facc_mod <- c(facc, facc_max_mod)
    facc_mod <- terra::app(facc_mod, "max")

    # Permet d'identifier les cellules ayant ete modifiee par la pente modifiee
    facc_diff <- !sum(facc == facc_mod)

    n_changes <- terra::global(facc_diff, fun = "sum", na.rm = TRUE)$sum

    # Pour remplacer l'accumulation de flux modifiée initiale par celle ayant l'accumulation de flux maximale
    facc <- facc_mod

    cat("\npass ", iteration, " (", n_changes, " > 0)", sep = "")

  }

  # Lissage final de SAGA : moyenne 3 x 3 seulement ou la fenetre contient
  # au moins une cellule modifiee par la propagation
  if(smooth){

    modified <- facc > facc_original
    touched <- terra::focal(modified, w = 3, fun = "max", na.rm = TRUE, na.policy = "omit")

    facc_mean <- terra::focal(facc, w = 3, fun = "mean", na.rm = TRUE, na.policy = "omit")

    facc <- terra::ifel(touched == 1, facc_mean, facc)

  }

  return(facc)

}
