dicovar = read.csv("dictionnaire_variables.csv")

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
        h1("Ceci est un titre de niveau 1"),
        fluidRow(
          column(width = 3,
                 h2("paramètres"),
                 selectInput(inputId = "var1", 
                             label = "Choisir une première variable :",
                             choices = dicovar$Nom_var,
                             multiple = FALSE),
                 selectInput(inputId = "var2", 
                             label = "Choisir une deuxième variable :",
                             choices = dicovar$Nom_var,
                             multiple = FALSE)
                 ),
          column(width = 6,
                 h2("Carte"),
                 leaflet::leafletOutput("map", height = 400)),
          column(width = 3,
                 h2("Graphique"))
        ),#fin fluidRow
        fluidRow(
          column(width = 9,
                 h2("Informations métriques"),
                 p("Première variable : ", textOutput("desc_var1", inline = TRUE)), #Ajout textOutput côté ui pour le champs description à afficher
                 p("Deuxième variable : ", textOutput("desc_var2", inline = TRUE)), #Ajout textOutput côté ui pour le champs description à afficher
                 ), 
          column(width = 3,
                 h2("Tableaux métriques"))
        )
      ),#end tabPanel Description
      tabPanel(
        "Discours",
        
      ),# end tabPanel Discours
      tabPanel(
        "Infos",
        p("blablablablablablabla")
      )#end tabPanel Infos
  )# end navbarPage
)

# SERVER

server <- function(input, output) {
  output$map=leaflet::renderLeaflet({carte_leaflet()})
  
  # Ajout renderText pour le textOutput pour output la description en fonction de $Nom_var choisi
  output$desc_var1 <- renderText({
    dicovar  |> 
      dplyr::filter(Nom_var == input$var1) |> 
      dplyr::pull(Desc)
  })

  # Ajout renderText pour le textOutput pour output la description en fonction de $Nom_var choisi
  output$desc_var2 <- renderText({
    dicovar  |> 
      dplyr::filter(Nom_var == input$var2) |> 
      dplyr::pull(Desc)
  })
  
}

# Lancement de l'application

shinyApp(ui = ui, server = server)