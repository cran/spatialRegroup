#' Reintegrer les communes candidates isolees
#' @param data Un objet sf avec colonne "candidate"
#' @param nb Matrice de voisinage
#' @return data avec candidats isoles remis a FALSE
#' @examples
#' library(sf)
#' make_sq <- function(x, y) {
#'   st_polygon(list(matrix(c(x,y,x+1,y,x+1,y+1,x,y+1,x,y), ncol=2, byrow=TRUE)))
#' }
#' toy <- st_sf(EPCI=c('A','A','B','A','B','B'),
#'   var1=c(1.0,1.2,3.8,1.1,3.9,3.7), var2=c(2.0,1.9,6.0,2.1,5.8,6.1),
#'   geometry=st_sfc(make_sq(0,0),make_sq(1,0),make_sq(2,0),
#'                   make_sq(0,1),make_sq(1,1),make_sq(2,1)))
#' toy[['candidate']] <- c(FALSE, TRUE, FALSE, FALSE, FALSE, FALSE)
#' nb  <- build_neighbors(toy)
#' res <- remove_isolates(toy, nb)
#' res[['candidate']]
#' @export
remove_isolates <- function(data, nb) {
  candidate_ids <- which(data$candidate)
  isolat_idx <- sapply(candidate_ids, function(i) {
    voisins <- unlist(nb[[i]])
    voisins <- voisins[!is.na(voisins) & voisins > 0]
    if (length(voisins) == 0) return(TRUE)
    !any(data$candidate[voisins])
  })
  a_corriger <- candidate_ids[isolat_idx]
  if (length(a_corriger) > 0) {
    message(length(a_corriger), " isolated candidate(s) reintegrated")
    data$candidate[a_corriger] <- FALSE
  } else {
    message("No isolated candidates detected")
  }
  return(data)
}
