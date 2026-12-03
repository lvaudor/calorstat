#' Cette fonction affiche les variables x et y (passées entre guillemets)
#' @param data Le dataframe contenant les variables à afficher
#' @param x Le nom de la variable x (entre guillemets)
#' @aliases Le nom de la variable y (entre guillemets)
affiche_tableau <- function(data, x, y) {
  df <- data.frame(
    x = data[[x]],
    y = data[[y]]
  )
  names(df) <- c(x, y)
  return(df)
}