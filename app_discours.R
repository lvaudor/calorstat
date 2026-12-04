# library(shiny)
# library(tidyverse)
# library(sf)
# library(leaflet)
# library(wordcloud)
# library(RColorBrewer)
# library(SnowballC)   # install.packages("SnowballC") 
# library(widyr)
# 
# library(tidytext)
# library(proustr)
# library(koRpus)
# library(ggwordcloud)
library(calorstat)
# ---- Données ---------------------------------------------------------------
data(corpus_tokenized)
tok=corpus_tokenized
base_quartiers <- read.csv(
  "data-raw/base_quartier.csv", 
  stringsAsFactors = FALSE,
  fileEncoding = "UTF-8"
)
articles_prep <- base_quartiers %>%
  mutate(texte_recherche = str_to_lower(paste(titre, texte)))
# ---- Interface --------------------------------------------------------------

ui <- fluidPage(
  titlePanel("Quartiers cités dans les articles de presse"),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      textInput(
        inputId = "recherche_texte",
        label = "Mot(s) à rechercher dans les articles :",
        value = "",
        placeholder = "Ex: vélo, tramway, insécurité..."
      ),
      helpText("Séparez plusieurs mots par une virgule (ex: vélo, piste). Laissez vide pour tout afficher."),
      
      radioButtons(
        inputId = "mode_recherche",
        label = "Si plusieurs mots :",
        choices = c("Au moins un mot (OU)" = "OU",
                    "Tous les mots (ET)" = "ET"),
        selected = "OU"
      ),
      
      hr(),
      h5("Nuage de mots"),
      checkboxInput(
        "famille",
        "Inclure les mots de la même famille (vélo, vélos, vélotaf...)",
        value = TRUE
      ),
      sliderInput("nb_mots", "Nombre de mots affichés :",
                  min = 20, max = 100, value = 50, step = 10),
      
      hr(),
      strong(textOutput("compteur_articles"))
    ),
    
    mainPanel(
      width = 9,
      tabsetPanel(
        tabPanel("Carte",
                 leafletOutput("carte", height = "80vh")),
        tabPanel("Nuage de mots",
                 textOutput("titre_nuage"),
                 plotOutput("nuage_mots", height = "75vh"))
      )
    )
  )
)

# ---- Serveur ----------------------------------------------------------------

server <- function(input, output, session) {
  
  # Mots saisis (nettoyés)
  mots_saisis <- reactive({
    str_split(str_trim(input$recherche_texte), ",")[[1]] %>%
      str_trim() %>%
      str_to_lower() %>%
      discard(~ .x == "")
  })
  
  # ---- Carte : filtrage + agrégation par quartier ----
  donnees_quartiers <- reactive({
    mots <- mots_saisis()
    
    if (length(mots) == 0) {
      df_filtre <- articles_prep
    } else {
      motifs <- paste0("(?<!\\w)", str_escape(mots), "(?!\\w)")
      
      if (input$mode_recherche == "OU") {
        df_filtre <- articles_prep %>%
          filter(str_detect(texte_recherche, regex(paste(motifs, collapse = "|"))))
      } else {
        df_filtre <- articles_prep
        for (m in motifs) {
          df_filtre <- df_filtre %>% filter(str_detect(texte_recherche, regex(m)))
        }
      }
    }
    
    df_filtre %>%
      filter(!is.na(localisation_quartiers), !is.na(lon), !is.na(lat)) %>%
      group_by(localisation_quartiers, lon, lat) %>%
      summarise(n_articles = n(), .groups = "drop")
  })
  
  output$compteur_articles <- renderText({
    total <- sum(donnees_quartiers()$n_articles)
    paste("Total :", total, "article(s) localisé(s)")
  })
  
  output$carte <- renderLeaflet({
    d <- donnees_quartiers()
    leaflet(d) %>%
      addTiles() %>%
      addCircleMarkers(
        lng = ~lon, lat = ~lat,
        radius = ~sqrt(n_articles) * 4,
        label = ~paste0(localisation_quartiers, " : ", n_articles, " article(s)"),
        fillOpacity = 0.6
      )
  })
  
  # ---- Nuage de mots : mots associés à la recherche ----
  donnees_nuage <- reactive({
    mots <- mots_saisis()
    
    # Pas de recherche : top global
    if (length(mots) == 0) {
      return(tok %>%
               count(mot, name = "freq", sort = TRUE) %>%
               slice_head(n = input$nb_mots))
    }
    
    # Clé de correspondance : racine (même famille) ou mot exact
    if (input$famille) {
      cibles  <- unique(wordStem(mots, language = "french"))
      tok_cle <- tok %>% mutate(cle = racine)
    } else {
      cibles  <- unique(mots)
      tok_cle <- tok %>% mutate(cle = mot)
    }
    
    # Articles qui contiennent le(s) mot(s) recherché(s)
    corresp <- tok_cle %>%
      filter(cle %in% cibles) %>%
      group_by(id_art) %>%
      summarise(n_cibles = n_distinct(cle), .groups = "drop")
    
    if (input$mode_recherche == "ET") {
      corresp <- corresp %>% filter(n_cibles == length(cibles))
    }
    
    # Mots qui apparaissent dans ces articles (on retire les mots recherchés eux-mêmes)
    tok_cle %>%
      semi_join(corresp, by = "id_art") %>%
      filter(!cle %in% cibles) %>%
      count(mot, name = "freq", sort = TRUE) %>%
      slice_head(n = input$nb_mots)
  })
  
  output$titre_nuage <- renderText({
    if (length(mots_saisis()) == 0) {
      "Mots les plus fréquents dans l'ensemble des articles"
    } else {
      paste0("Mots les plus associés à : ", paste(mots_saisis(), collapse = ", "))
    }
  })
  
  output$nuage_mots <- renderPlot({
    d <- donnees_nuage()
    validate(need(nrow(d) > 0, "Aucun article ne correspond à cette recherche."))
    
    par(mar = c(0, 0, 0, 0))
    set.seed(42)  # disposition stable à chaque rafraîchissement
    wordcloud(
      d$mot, d$freq,
      random.order = FALSE,
      colors = RColorBrewer::brewer.pal(8, "Dark2")
    )
  })
}

shinyApp(ui, server)