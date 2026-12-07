# ------------------------------------------------------------------------------
# Ressources génomiques des mils : explorateur interactif
# Application associée à : Kasule F., Diack O., Mbaye M., Kakeeto R.,
# Econopouly B. F. (2024). Genomic resources, opportunities, and prospects for
# accelerated improvement of millets. Theoretical and Applied Genetics, 137, 273.
# https://doi.org/10.1007/s00122-024-04777-9
#
# Lancer :  shiny::runApp()   (depuis le dossier qui contient app.R et data/)
# Packages : install.packages(c("shiny", "bslib", "dplyr", "plotly", "DT"))
# ------------------------------------------------------------------------------

library(shiny)
library(bslib)
library(dplyr)
library(plotly)
library(DT)

# ---- Données -----------------------------------------------------------------

lire <- function(fichier) {
  read.csv(file.path("data", fichier), encoding = "UTF-8",
           stringsAsFactors = FALSE, na.strings = c("", "NA"))
}

assemblages <- lire("assemblages.csv")
fao_pays    <- lire("fao_pays.csv")
fao_regions <- lire("fao_regions.csv")

# Les onze mils de la revue, y compris les deux espèces sans assemblage public
cultures_ordre <- c(
  "Millet des oiseaux", "Sorgho", "Millet commun", "Mil à chandelle",
  "Éleusine", "Tef", "Fonio", "Petit mil", "Millet barnyard indien",
  "Millet barnyard japonais", "Millet kodo"
)
continents_ordre <- c("Afrique", "Asie", "Europe", "Amérique du Nord", "Océanie")

indicateurs <- c(
  "Rendement (t/ha)" = "rendement_t_ha",
  "Production (t)"   = "production_t",
  "Surface (ha)"     = "surface_ha"
)

annees <- range(fao_pays$annee)
seuil_surface <- 10000  # ha, seuil minimal pour la carte et le classement des rendements

# ---- Thème : argenté, violet aubergine, doré ---------------------------------

aubergine <- "#4B2142"
aubergine_fonce <- "#2E1429"
dore <- "#C9A227"
argent <- "#C9CBD3"
argent_clair <- "#F3F4F7"

couleurs_continents <- c(
  "Afrique" = dore, "Asie" = aubergine, "Europe" = "#9799A6",
  "Amérique du Nord" = "#8E5A8F", "Océanie" = "#2F4858"
)
palette_series <- c(aubergine, dore, "#8E5A8F", "#2F4858", "#9799A6",
                    "#B5651D", "#5B7B7A", "#A23E48")
echelle_carte <- list(c(0, "#EFE8F0"), c(0.5, "#8E5A8F"), c(1, aubergine_fonce))

theme_app <- bs_theme(
  version = 5,
  bg = argent_clair, fg = aubergine_fonce,
  primary = aubergine, secondary = dore,
  base_font = font_collection("Inter", "Segoe UI", "Helvetica Neue", "Arial", "sans-serif"),
  "navbar-bg" = aubergine
) |>
  bs_add_rules(sprintf("
    .navbar { border-bottom: 3px solid %s; }
    .navbar .navbar-brand, .navbar .nav-link { color: #F3F4F7 !important; }
    .navbar .nav-link.active { color: %s !important; font-weight: 600; }
    .card { border: 1px solid %s; border-radius: 10px; box-shadow: none; }
    .card-header { background: #FFFFFF; font-weight: 600; border-bottom: 1px solid %s; }
    .bslib-sidebar-layout > .sidebar { background: #FFFFFF; }
    .chiffre { background: #FFFFFF; border: 1px solid %s; border-left: 4px solid %s;
               border-radius: 10px; padding: 14px 18px; height: 100%%; }
    .chiffre .valeur { font-size: 1.9rem; font-weight: 700; color: %s; line-height: 1.1; }
    .chiffre .libelle { font-size: 0.85rem; color: #5A4A5C; }
    a { color: %s; }
  ", dore, dore, argent, argent, argent, dore, aubergine, aubergine))

chiffre <- function(id, libelle) {
  div(class = "chiffre",
      div(class = "valeur", textOutput(id, inline = TRUE)),
      div(class = "libelle", libelle))
}

mise_en_page_graphique <- function(p, ...) {
  p |>
    layout(
      paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
      font = list(color = aubergine_fonce),
      margin = list(l = 10, r = 10, t = 10, b = 10),
      ...
    ) |>
    config(displaylogo = FALSE,
           modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d"))
}

geo_monde <- list(
  showframe = FALSE, showcoastlines = FALSE, showcountries = TRUE,
  countrycolor = "#FFFFFF", showland = TRUE, landcolor = "#E3E4EA",
  bgcolor = "rgba(0,0,0,0)", projection = list(type = "natural earth")
)

format_nombre <- function(x, decimales = 0) {
  format(round(x, decimales), big.mark = " ", decimal.mark = ",",
         nsmall = decimales, scientific = FALSE, trim = TRUE)
}

# ---- Interface ---------------------------------------------------------------

ui <- page_navbar(
  title = "Ressources génomiques des mils",
  theme = theme_app,
  fillable = FALSE,

  # ---------------------------------------------------------- Assemblages ----
  nav_panel(
    "Assemblages",
    layout_sidebar(
      sidebar = sidebar(
        width = 290,
        selectizeInput("a_cultures", "Culture", choices = cultures_ordre,
                       multiple = TRUE,
                       options = list(placeholder = "Toutes les cultures")),
        selectizeInput("a_continents", "Continent d'origine",
                       choices = continents_ordre, multiple = TRUE,
                       options = list(placeholder = "Tous les continents")),
        checkboxInput("a_longues", "Lectures longues uniquement (PacBio, Nanopore)", FALSE),
        checkboxInput("a_hors_article",
                      "Inclure les assemblages du dépôt non comptés dans l'article", FALSE),
        hr(),
        p(class = "small text-muted",
          "L'origine est la dernière origine géographique connue du génome assemblé.")
      ),
      layout_columns(
        col_widths = c(3, 3, 3, 3),
        chiffre("a_n", "assemblages de novo publics"),
        chiffre("a_n_cultures", "cultures représentées"),
        chiffre("a_n_pays", "pays d'origine"),
        chiffre("a_part_afrique", "d'origine africaine")
      ),
      br(),
      layout_columns(
        col_widths = c(6, 6),
        card(card_header("Assemblages par culture et par continent"),
             plotlyOutput("a_barres", height = 400)),
        card(card_header("Origine géographique des génomes assemblés"),
             plotlyOutput("a_carte", height = 400))
      ),
      card(card_header("Liste des assemblages"),
           DTOutput("a_table"))
    )
  ),

  # ----------------------------------------------------------- Production ----
  nav_panel(
    "Production",
    layout_sidebar(
      sidebar = sidebar(
        width = 290,
        radioButtons("p_culture", "Culture", choices = c("Sorgho", "Mil"), inline = TRUE),
        selectInput("p_indicateur", "Indicateur", choices = indicateurs),
        radioButtons("p_niveau", "Comparer", inline = TRUE,
                     choices = c("Régions" = "regions", "Pays" = "pays")),
        selectizeInput("p_entites", "Régions ou pays", choices = NULL, multiple = TRUE),
        sliderInput("p_annee", "Année de la carte et du classement",
                    min = annees[1], max = annees[2], value = annees[2],
                    step = 1, sep = ""),
        hr(),
        p(class = "small text-muted",
          "« Mil » regroupe les mils hors sorgho, comme dans FAOSTAT. ",
          "Le rendement est le rapport production / surface. ",
          "Pour le rendement, la carte et le classement ne retiennent que les pays ",
          "cultivant au moins 10 000 ha.")
      ),
      layout_columns(
        col_widths = c(4, 4, 4),
        chiffre("p_monde", "moyenne mondiale"),
        chiffre("p_ao", "Afrique de l'Ouest"),
        chiffre("p_as", "Asie du Sud")
      ),
      br(),
      card(card_header(textOutput("p_titre_serie", inline = TRUE)),
           plotlyOutput("p_serie", height = 380)),
      layout_columns(
        col_widths = c(7, 5),
        card(card_header(textOutput("p_titre_carte", inline = TRUE)),
             plotlyOutput("p_carte", height = 400)),
        card(card_header(textOutput("p_titre_top", inline = TRUE)),
             plotlyOutput("p_top", height = 400))
      )
    )
  ),

  # ------------------------------------------------------------- À propos ----
  nav_panel(
    "À propos",
    div(
      style = "max-width: 820px; margin: 0 auto;",
      card(
        card_header("Publication associée"),
        p("Kasule, F., Diack, O., Mbaye, M., Kakeeto, R., & Econopouly, B. F. (2024). ",
          "Genomic resources, opportunities, and prospects for accelerated improvement of millets. ",
          tags$em("Theoretical and Applied Genetics, 137"), ", 273."),
        p(tags$a(href = "https://doi.org/10.1007/s00122-024-04777-9", target = "_blank",
                 "https://doi.org/10.1007/s00122-024-04777-9"))
      ),
      card(
        card_header("Ce que montre l'application"),
        tags$ul(
          tags$li(tags$b("Assemblages : "),
                  "l'inventaire des assemblages de novo publics des mils majeurs et mineurs ",
                  "recensés dans l'article (Tableaux 4, 5 et 6), avec leur origine géographique, ",
                  "la technologie de séquençage et la référence."),
          tags$li(tags$b("Production : "),
                  "les surfaces, la production et le rendement du sorgho et du mil de ",
                  annees[1], " à ", annees[2], ", par pays et par région.")
        )
      ),
      card(
        card_header("Sources des données"),
        tags$ul(
          tags$li("Assemblages : compilation des auteurs à partir de la littérature et des bases ",
                  "publiques (NCBI, Phytozome), alignée sur la version publiée de l'article."),
          tags$li("Production : FAOSTAT, cultures et produits animaux (FAO, 2023)."),
          tags$li("Code et données : ",
                  tags$a(href = "https://github.com/mmbaye/Genomics-CIWA", target = "_blank",
                         "github.com/mmbaye/Genomics-CIWA"))
        ),
        p(class = "small text-muted",
          "Deux assemblages présents dans le dépôt ne sont pas comptés dans l'article ",
          "(Sorghum propinquum S3691-1 et la version phasée de Jinshu7) ; ",
          "une case de l'onglet Assemblages permet de les afficher.")
      ),
      card(
        card_header("Contact"),
        p("Dr Modou Mbaye, CERAAS, Institut Sénégalais de Recherches Agricoles (ISRA), Thiès, Sénégal.")
      )
    )
  )
)

# ---- Serveur -----------------------------------------------------------------

server <- function(input, output, session) {

  # ---------------------------------------------------------- Assemblages ----
  a_donnees <- reactive({
    d <- assemblages
    if (!isTRUE(input$a_hors_article)) d <- d[d$dans_article == "oui", ]
    if (length(input$a_cultures) > 0) d <- d[d$culture %in% input$a_cultures, ]
    if (length(input$a_continents) > 0) d <- d[d$continent %in% input$a_continents, ]
    if (isTRUE(input$a_longues)) d <- d[d$lectures_longues == "oui", ]
    d
  })

  output$a_n <- renderText(nrow(a_donnees()))
  output$a_n_cultures <- renderText(length(unique(a_donnees()$culture)))
  output$a_n_pays <- renderText(length(unique(a_donnees()$pays)))
  output$a_part_afrique <- renderText({
    d <- a_donnees()
    if (nrow(d) == 0) return("0 %")
    paste0(format_nombre(100 * mean(d$continent == "Afrique")), " %")
  })

  output$a_barres <- renderPlotly({
    d <- a_donnees()
    validate(need(nrow(d) > 0, "Aucun assemblage ne correspond aux filtres."))
    compte <- d |>
      count(culture, continent, name = "n") |>
      mutate(
        culture = factor(culture, levels = rev(cultures_ordre)),
        continent = factor(continent, levels = continents_ordre)
      )
    plot_ly(
      compte, y = ~culture, x = ~n, color = ~continent,
      colors = couleurs_continents, type = "bar", orientation = "h",
      hovertemplate = "%{y}<br>%{x} assemblage(s)<extra>%{fullData.name}</extra>"
    ) |>
      mise_en_page_graphique(
        barmode = "stack",
        xaxis = list(title = "Nombre d'assemblages", gridcolor = "#E3E4EA"),
        yaxis = list(title = "", categoryorder = "array",
                     categoryarray = rev(cultures_ordre)),
        legend = list(orientation = "h", y = -0.2)
      )
  })

  output$a_carte <- renderPlotly({
    d <- a_donnees()
    validate(need(nrow(d) > 0, "Aucun assemblage ne correspond aux filtres."))
    par_pays <- d |>
      group_by(iso3, pays) |>
      summarise(n = n(),
                detail = paste(sort(unique(culture)), collapse = ", "),
                .groups = "drop")
    plot_ly(
      par_pays, type = "choropleth", locations = ~iso3, z = ~n,
      text = ~paste0(pays, "<br>", n, " assemblage(s)<br>", detail),
      hoverinfo = "text", colorscale = echelle_carte,
      marker = list(line = list(color = "#FFFFFF", width = 0.5)),
      colorbar = list(title = "Assemblages", thickness = 12, len = 0.6)
    ) |>
      mise_en_page_graphique(geo = geo_monde)
  })

  output$a_table <- renderDT({
    d <- a_donnees() |>
      transmute(
        Culture = culture,
        `Espèce` = paste(genre, espece),
        Identifiant = identifiant,
        Origine = pays,
        Continent = continent,
        Technologie = technologie,
        `Référence` = reference
      )
    datatable(
      d, rownames = FALSE, filter = "top",
      options = list(
        pageLength = 10, scrollX = TRUE,
        language = list(
          search = "Rechercher :", lengthMenu = "Afficher _MENU_ lignes",
          info = "_START_ à _END_ sur _TOTAL_ assemblages",
          infoEmpty = "Aucun assemblage", zeroRecords = "Aucun résultat",
          infoFiltered = "(filtré sur _MAX_)",
          paginate = list(previous = "Précédent", `next` = "Suivant")
        )
      )
    ) |>
      formatStyle("Espèce", fontStyle = "italic")
  })

  # ----------------------------------------------------------- Production ----
  libelle_indicateur <- reactive(names(indicateurs)[indicateurs == input$p_indicateur])

  observeEvent(list(input$p_niveau, input$p_culture), {
    req(input$p_niveau, input$p_culture)
    if (input$p_niveau == "regions") {
      choix <- sort(unique(fao_regions$region))
      defaut <- c("Monde", "Afrique de l'Ouest", "Asie du Sud")
    } else {
      d <- fao_pays[fao_pays$culture == input$p_culture, ]
      choix <- sort(unique(d$pays))
      dernier <- d[d$annee == max(d$annee), ]
      defaut <- head(dernier$pays[order(-dernier$production_t)], 5)
    }
    updateSelectizeInput(session, "p_entites", choices = choix,
                         selected = defaut, server = FALSE)
  })

  p_serie_donnees <- reactive({
    req(input$p_entites)
    if (input$p_niveau == "regions") {
      d <- fao_regions[fao_regions$culture == input$p_culture &
                         fao_regions$region %in% input$p_entites, ]
      d$entite <- d$region
    } else {
      d <- fao_pays[fao_pays$culture == input$p_culture &
                      fao_pays$pays %in% input$p_entites, ]
      d$entite <- d$pays
    }
    d$valeur <- d[[input$p_indicateur]]
    d[order(d$entite, d$annee), ]
  })

  valeur_region <- function(region) {
    d <- fao_regions[fao_regions$culture == input$p_culture &
                       fao_regions$region == region &
                       fao_regions$annee == input$p_annee, ]
    if (nrow(d) == 0) return("n.d.")
    v <- d[[input$p_indicateur]][1]
    if (input$p_indicateur == "rendement_t_ha") {
      paste(format_nombre(v, 2), "t/ha")
    } else if (input$p_indicateur == "production_t") {
      paste(format_nombre(v / 1e6, 1), "Mt")
    } else {
      paste(format_nombre(v / 1e6, 1), "Mha")
    }
  }
  output$p_monde <- renderText(valeur_region("Monde"))
  output$p_ao <- renderText(valeur_region("Afrique de l'Ouest"))
  output$p_as <- renderText(valeur_region("Asie du Sud"))

  output$p_titre_serie <- renderText(
    paste0(input$p_culture, " : ", tolower(libelle_indicateur()),
           ", ", annees[1], "-", annees[2])
  )
  output$p_titre_carte <- renderText(
    paste0(input$p_culture, " : ", tolower(libelle_indicateur()),
           " par pays en ", input$p_annee)
  )
  output$p_titre_top <- renderText(
    paste0("Dix premiers pays en ", input$p_annee)
  )

  output$p_serie <- renderPlotly({
    d <- p_serie_donnees()
    validate(need(nrow(d) > 0, "Choisissez au moins une région ou un pays."))
    n <- length(unique(d$entite))
    plot_ly(
      d, x = ~annee, y = ~valeur, color = ~entite,
      colors = rep_len(palette_series, n),
      type = "scatter", mode = "lines", line = list(width = 2.5),
      hovertemplate = "%{x} : %{y:,.2f}<extra>%{fullData.name}</extra>"
    ) |>
      mise_en_page_graphique(
        xaxis = list(title = "", gridcolor = "#E3E4EA"),
        yaxis = list(title = libelle_indicateur(), gridcolor = "#E3E4EA",
                     rangemode = "tozero"),
        legend = list(orientation = "h", y = -0.15),
        hovermode = "x unified",
        separators = ", "
      )
  })

  p_annee_donnees <- reactive({
    d <- fao_pays[fao_pays$culture == input$p_culture &
                    fao_pays$annee == input$p_annee, ]
    # Rendement : on écarte les très petites surfaces (sorgho fourrager, etc.),
    # dont les rendements extrêmes fausseraient la carte et le classement.
    if (input$p_indicateur == "rendement_t_ha") d <- d[d$surface_ha >= seuil_surface, ]
    d$valeur <- d[[input$p_indicateur]]
    d
  })

  output$p_carte <- renderPlotly({
    d <- p_annee_donnees()
    validate(need(nrow(d) > 0, "Pas de données pour cette année."))
    plot_ly(
      d, type = "choropleth", locations = ~iso3, z = ~valeur,
      text = ~paste0(pays, "<br>", format_nombre(valeur, 2)),
      hoverinfo = "text", colorscale = echelle_carte,
      marker = list(line = list(color = "#FFFFFF", width = 0.5)),
      colorbar = list(title = "", thickness = 12, len = 0.6)
    ) |>
      mise_en_page_graphique(geo = geo_monde)
  })

  output$p_top <- renderPlotly({
    d <- p_annee_donnees()
    validate(need(nrow(d) > 0, "Pas de données pour cette année."))
    d <- head(d[order(-d$valeur), ], 10)
    d$pays <- factor(d$pays, levels = rev(d$pays))
    plot_ly(
      d, y = ~pays, x = ~valeur, type = "bar", orientation = "h",
      marker = list(color = aubergine),
      hovertemplate = "%{y} : %{x:,.2f}<extra></extra>"
    ) |>
      mise_en_page_graphique(
        xaxis = list(title = libelle_indicateur(), gridcolor = "#E3E4EA"),
        yaxis = list(title = ""),
        separators = ", "
      )
  })
}

shinyApp(ui, server)
