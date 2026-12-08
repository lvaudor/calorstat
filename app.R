dicovar = read.csv("data-raw/dictionnaire_variables.csv") |> 
  dplyr::filter(Theme!="Température")
data(calordat)

# Préparation et nettoyage des choix pour que la courbe de régression s'affiche bien
valeurs <- trimws(as.character(dicovar$Var))
noms <- trimws(as.character(dicovar$Nom_var))
choix_variables <- stats::setNames(valeurs, noms)


ui <- fluidPage(
  tags$head(tags$link(rel = "stylesheet",
                      type = "text/css",
                      href = "style.css")),
  navbarPage(
    title =
      img(
        src = "img/logo.png",
        height = 35,
        width = 100
      ),
    id = "main_menu_tab",
      # Navigation principale
      tabPanel(
        "Description",
        fluidRow(
          column(width = 2,
                 h2("Paramètres"),
                 selectInput(inputId = "var1", 
                             label = "Choisir une première variable :",
                             choices = choix_variables,
                             multiple = FALSE),
                 selectInput(inputId = "var2", 
                             label = "Choisir une deuxième variable :",
                             choices = choix_variables,
                             multiple = FALSE,
                             selected= choix_variables[2])
                 ), # Fin colonne Paramètres
          column(width = 6,
                 h2("Carte"),
                 leaflet::leafletOutput("map", height = 400)
                 ), # Fin colonne Carte
          column(width = 4,
                 h2("Courbe de régression"),
                 plotOutput(outputId = "plot_reg",
                            width = "100%",
                            height = "400px"),
                 
                 div(
                   style = "display: flex; gap: 10px; align-items: center;",
                   checkboxInput(inputId = "log_x", label = "Log sur l'axe X", value = FALSE),
                   checkboxInput(inputId = "log_y", label = "Log sur l'axe Y", value = FALSE))
                 
                 ) # Fin colonne Courbe de régression 
        ), # Fin fluidRow
        fluidRow(
          column(width = 8,
                 h2("Informations métriques"),
                 p("Première variable : ", textOutput("desc_var1", inline = TRUE)), #Ajout textOutput côté ui pour le champs description à afficher
                 p("Deuxième variable : ", textOutput("desc_var2", inline = TRUE)), #Ajout textOutput côté ui pour le champs description à afficher
                 ), # Fin colonne Informations 
          column(width = 4,
                 h2("Tableau métriques"),
                 dataTableOutput("tableau")
                 )# Fin colonne Tableau
        )# Fin fluidRow 
      ), # Fin tabPanel Description
      tabPanel(
        "Discours"
        
      ),# Fin tabPanel Discours
      tabPanel(
        "Infos",
        p("blablablablablablabla")
      )# Fin tabPanel Infos
  )# Fin navbarPage
)

# SERVER

server <- function(input, output) {
  

  calordat_select=reactive({
    calordat <- calordat |>
      dplyr::select(nom_iris, code_iris, input$var1, input$var2)
  })
  
  output$map = leaflet::renderLeaflet({
    creer_carte_iris(
      data_sf = calordat,
      var_col = input$var1,
      titre = dicovar$Nom_var[which(dicovar$Var==input$var1)],
      titre_legende = input$var1,
      sources = "INSEE / IGN"
    )  
    
  })
  
  # Pour afficher le graphique
  output$plot_reg <- renderPlot({
    # S'assure que les variables sont sélectionnées avant d'exécuter le code
    req(input$var1, input$var2)
    graph_reg(data = calordat_select(), 
              x_choix = input$var1, 
              y_choix = input$var2,
              log_x = input$log_x, 
              log_y = input$log_y)
  })
  
  # Ajout renderText pour le textOutput pour output la description en fonction de $Nom_var choisi
  output$desc_var1 <- renderText({
    req(input$var1)
    dicovar  |> 
      dplyr::filter(Var == input$var1) |> 
      dplyr::pull(Desc)
  })

  # Ajout renderText pour le textOutput pour output la description en fonction de $Nom_var choisi
  output$desc_var2 <- renderText({
    req(input$var2)
    dicovar  |> 
      dplyr::filter(Var == input$var2) |> 
      dplyr::pull(Desc)
  })
  
  output$tableau <-renderDataTable({
    calordat_select() |> 
      sf::st_drop_geometry()
  })
  
}

# Lancement de l'application

shinyApp(ui = ui, server = server)