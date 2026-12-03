# UI

ui <- fluidPage(

  titlePanel("Affichage du tableau"),

  sidebarLayout(

    sidebarPanel(

      selectInput("x", "Choisir la variable X",
                  choices = names(data)),

      selectInput("y", "Choisir la variable Y",
                  choices = names(data))

    ),

    mainPanel(

      # Présente les mêmes variables sous forme de données brutes, d'effectifs et de pourcentages.
      tabsetPanel(
        tabPanel(
          # Affiche les valeurs observées pour les deux variables choisies.
          "Observations",
          tableOutput("tableau")
        ),
        tabPanel(
          # Affiche le nombre d'observations pour chaque combinaison de X et Y.
          "Effectifs f(x,y)",
          tableOutput("effectifs")
        ),
        tabPanel(
          # Affiche les effectifs conjoints exprimés en pourcentage du total.
          "Fréquences (%)",
          tableOutput("frequences")
        )
      )

    )
  )
)

# SERVER

server <- function(input, output) {

  # Affiche côte à côte les valeurs des variables sélectionnées.
  output$tableau <- renderTable({

    affiche_tableau(data, input$x, input$y)

  })

  # Convertit le tableau croisé en tableau affichable dans Shiny.
  output$effectifs <- renderTable({

    as.data.frame.matrix(calcule_fxy(data, input$x, input$y))

  }, rownames = TRUE)

  # Calcule les fréquences conjointes en pourcentage du nombre total d'observations.
  output$frequences <- renderTable({

    fxy <- calcule_fxy(data, input$x, input$y)
    as.data.frame.matrix(round(100 * prop.table(fxy), 2))

  }, rownames = TRUE)
}