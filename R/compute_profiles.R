#' Calculer les profils moyens par groupe
#' @param data Un objet sf
#' @param group_var Variable de groupe
#' @param vars_attr Variables attributaires
#' @return data.frame des profils moyens par groupe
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
#' toy[['candidate']] <- FALSE
#' profiles <- compute_profiles(toy, 'EPCI', c('var1', 'var2'))
#' profiles
#' @export
compute_profiles <- function(data, group_var, vars_attr) {
  data |>
    sf::st_drop_geometry() |>
    dplyr::filter(!candidate) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(group_var))) |>
    dplyr::summarise(
      dplyr::across(dplyr::all_of(vars_attr), \(x) mean(x, na.rm = TRUE)),
      .groups = "drop"
    )
}
