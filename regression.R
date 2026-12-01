## Libraries
library(ggplot2)
library(ggpmisc)
library(rlang)

## Fonction pour un graphique avec une courbe de régression
grah_reg <- function(data,
                     x_choix, 
                     y_choix, 
                     log_x = FALSE, 
                     log_y = FALSE,
                     label_x = NULL, 
                     label_y = NULL
){
  # Gestion dynamique du nom des axes en fcontion de la variable choisie
  if (is.null(label_x)) label_x <- as_label(enquo(x_choix))
  if (is.null(label_y)) label_y <- as_label(enquo(y_choix))
  
  # Pour les log()
  if (log_x) label_x <- paste0("log(", label_x, ")")
  if (log_y) label_y <- paste0("log(", label_y, ")")
  
  # Définition des paramètres x et y pour le graphique
  x_var <- if (log_x) expr(log({{ x_choix }})) else expr({{ x_choix }})
  y_var <- if (log_y) expr(log({{ y_choix }})) else expr({{ y_choix }})
  
  # Création du graphique
  graph <- ggplot(data, aes(x = !!x_var, y = !!y_var)) +
    # Valeur du jeu de données
    geom_point(color = "#515151", size = 3) +
    # Courbe de régression
    geom_smooth(method = "lm", se = FALSE, color = "#BE5103") +
    # Affichage de la p-value et du R²
    stat_poly_eq(aes(label = paste(after_stat(rr.label), after_stat(p.value.label), sep = "~~~~")), 
                 formula = y ~ x, parse = TRUE, label.x = "right", label.y = "top", color = "#BE5103", size = 6) +
    
    # Couleurs à revoir en fonction de la charte graphique
    theme_minimal(base_size = 14) +
    
    # Thème à personnaliser selon la charte graphique
    theme(plot.title = element_text(family = "Arial", size = 25L, face = "bold", hjust = 0.5),
          plot.caption = element_text(family = "Arial", size = 8L, face = "italic", hjust = c(1, 0)),
          axis.title = element_text(family = "Arial", size = 15L),
          axis.text.x = element_text(family = "Arial", size = 12L),
          axis.text.y = element_text(family = "Arial", size = 12L)) +
    
    # Gestion de l'habillage (à voir pour les sources)
    labs(title = "Courbe de régression", 
         x = label_x, 
         y = label_y,
         caption = c("GEONUM, 2026", "Sources : ???, 2021"))
  
  return(graph)  
}
