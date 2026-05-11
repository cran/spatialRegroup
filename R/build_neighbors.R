#' Construire la matrice de voisinage spatial
#' @param data Un objet sf
#' @param type "queen" ou "rook"
#' @return Un objet nb (spdep)
#' @examples
#' library(sf)
#' make_sq <- function(x, y) {
#'   st_polygon(list(matrix(
#'     c(x, y, x+1, y, x+1, y+1, x, y+1, x, y),
#'     ncol = 2, byrow = TRUE
#'   )))
#' }
#' toy <- st_sf(
#'   EPCI = c('A', 'A', 'B', 'A', 'B', 'B'),
#'   var1 = c(1.0, 1.2, 3.8, 1.1, 3.9, 3.7),
#'   var2 = c(2.0, 1.9, 6.0, 2.1, 5.8, 6.1),
#'   geometry = st_sfc(
#'     make_sq(0,0), make_sq(1,0), make_sq(2,0),
#'     make_sq(0,1), make_sq(1,1), make_sq(2,1)
#'   )
#' )
#' nb <- build_neighbors(toy)
#' length(nb)  # 6 elements (un par commune)
#' @export
build_neighbors <- function(data, type = "queen") {
  if (!inherits(data, "sf")) stop("'data' must be an sf object")
  nb <- if (type == "queen") {
    spdep::poly2nb(data, queen = TRUE)
  } else {
    spdep::poly2nb(data, queen = FALSE)
  }
  stopifnot(length(nb) == nrow(data))
  return(nb)
}
