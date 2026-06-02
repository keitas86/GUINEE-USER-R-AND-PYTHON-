library(shiny)
library(shinydashboard)
library(readxl)
library(data.table)
library(ggplot2)
library(DT)
library(leaflet)
library(sf)
library(dplyr)
library(scales)

shp_region <- st_read(
  "C:/Users/KEITA/OneDrive/Desktop/Analyse_spatiale/data_geo/gadm41_GIN_1.shp",
  quiet = TRUE
)

shp_prefecture <- st_read(
  "C:/Users/KEITA/OneDrive/Desktop/Analyse_spatiale/data_geo/gadm41_GIN_2.shp",
  quiet = TRUE
)

NOM_REGION <- "NAME_1"
NOM_PREFECTURE <- "NAME_2"

shp_region$NOM <- shp_region[[NOM_REGION]]
shp_prefecture$NOM <- shp_prefecture[[NOM_PREFECTURE]]

donnees_defaut <- data.table(
  Region = c("Conakry", "Kindia", "Labé"),
  Prefecture = c("Conakry", "Kindia", "Labé"),
  Maladie = c("Paludisme", "Choléra", "Rougeole"),
  Nombre_cas = c(0, 0, 0),
  Age = c(25, 30, 20),
  Sexe = c("M", "F", "M")
)

ui <- dashboardPage(
  dashboardHeader(
    title = "Surveillance épidémiologique",
    tags$li(
      class = "dropdown",
      style = "padding:8px 16px;color:white;",
      uiOutput("statut_import")
    )
  ),

  dashboardSidebar(
    sidebarMenu(
      id = "tabs",
      menuItem("Importer", tabName = "import", icon = icon("upload")),
      menuItem("Tableau de bord", tabName = "dashboard", icon = icon("chart-bar")),
      menuItem("Carte régions", tabName = "carte_reg", icon = icon("map")),
      menuItem("Carte préfectures", tabName = "carte_pref", icon = icon("map-marked-alt")),
      menuItem("Données brutes", tabName = "donnees", icon = icon("table"))
    )
  ),

  dashboardBody(
    tabItems(
      tabItem(
        tabName = "import",
        fluidRow(
          box(
            title = "Importer un fichier Excel",
            width = 12,
            status = "primary",
            solidHeader = TRUE,

            fileInput(
              "fichier_excel",
              "Choisir un fichier Excel",
              accept = c(".xlsx", ".xls")
            ),

            uiOutput("select_feuille"),

            checkboxInput(
              "header",
              "La première ligne est l'en-tête",
              value = TRUE
            ),

            actionButton(
              "valider_import",
              "Charger les données",
              icon = icon("check"),
              class = "btn-success"
            )
          )
        ),

        fluidRow(
          box(
            title = "Aperçu des données importées",
            width = 12,
            status = "success",
            solidHeader = TRUE,
            uiOutput("apercu_info"),
            DTOutput("apercu_table")
          )
        )
      ),

      tabItem(
        tabName = "dashboard",

        fluidRow(
          box(
            width = 12,
            status = "info",
            fluidRow(
              column(3, uiOutput("filtre_region")),
              column(3, uiOutput("filtre_maladie")),
              column(3, uiOutput("filtre_age")),
              column(
                3,
                br(),
                actionButton(
                  "reset_filtres",
                  "Réinitialiser",
                  icon = icon("undo")
                )
              )
            )
          )
        ),

        fluidRow(
          valueBoxOutput("vbox_total", width = 3),
          valueBoxOutput("vbox_maladie", width = 3),
          valueBoxOutput("vbox_region", width = 3),
          valueBoxOutput("vbox_letalite", width = 3)
        ),

        fluidRow(
          box(
            title = "Cas par région",
            width = 6,
            status = "primary",
            solidHeader = TRUE,
            plotOutput("plot_region", height = 320)
          ),
          box(
            title = "Cas par maladie",
            width = 6,
            status = "warning",
            solidHeader = TRUE,
            plotOutput("plot_maladie", height = 320)
          )
        ),

        fluidRow(
          box(
            title = "Cas par préfecture et maladie",
            width = 12,
            status = "danger",
            solidHeader = TRUE,
            plotOutput("plot_prefecture", height = 420)
          )
        )
      ),

      tabItem(
        tabName = "carte_reg",
        fluidRow(
          box(
            title = "Carte des cas par région",
            width = 12,
            status = "primary",
            solidHeader = TRUE,
            uiOutput("filtre_maladie_carte_reg"),
            leafletOutput("carte_region", height = 560)
          )
        )
      ),

      tabItem(
        tabName = "carte_pref",
        fluidRow(
          box(
            title = "Carte des cas par préfecture",
            width = 12,
            status = "success",
            solidHeader = TRUE,
            uiOutput("filtre_maladie_carte_pref"),
            leafletOutput("carte_prefecture", height = 560)
          )
        )
      ),

      tabItem(
        tabName = "donnees",
        fluidRow(
          box(
            title = "Données filtrées",
            width = 12,
            status = "primary",
            solidHeader = TRUE,
            downloadButton("telecharger", "Télécharger CSV filtré"),
            br(), br(),
            DTOutput("table_donnees")
          )
        )
      )
    )
  )
)

server <- function(input, output, session) {

  donnees_actives <- reactiveVal(donnees_defaut)
  fichier_info <- reactiveVal(NULL)

  output$select_feuille <- renderUI({
    req(input$fichier_excel)
    feuilles <- excel_sheets(input$fichier_excel$datapath)

    selectInput(
      "feuille",
      "Choisir la feuille",
      choices = feuilles,
      selected = feuilles[1]
    )
  })

  donnees_apercu <- reactive({
    req(input$fichier_excel, input$feuille)

    tryCatch({
      as.data.table(
        read_excel(
          input$fichier_excel$datapath,
          sheet = input$feuille,
          col_names = input$header
        )
      )
    }, error = function(e) {
      NULL
    })
  })

  output$apercu_table <- renderDT({
    d <- donnees_apercu()

    if (is.null(d) || nrow(d) == 0) {
      return(datatable(data.frame(Message = "Aucune donnée disponible")))
    }

    datatable(
      head(d, 20),
      options = list(pageLength = 10, scrollX = TRUE),
      rownames = FALSE
    )
  })

  output$apercu_info <- renderUI({
    d <- donnees_apercu()

    if (is.null(d)) {
      return(NULL)
    }

    div(
      style = "background:#d4edda;padding:10px;border-radius:4px;color:#155724;",
      icon("check-circle"),
      strong(" Fichier lu avec succès : "),
      paste0(nrow(d), " lignes × ", ncol(d), " colonnes")
    )
  })

  observeEvent(input$valider_import, {
    d <- donnees_apercu()

    if (is.null(d) || nrow(d) == 0) {
      showNotification("Aucune donnée à charger.", type = "error")
      return(NULL)
    }

    names(d) <- trimws(names(d))

    colonnes_requises <- c(
      "Region",
      "Prefecture",
      "Maladie",
      "Nombre_cas"
    )

    colonnes_manquantes <- setdiff(colonnes_requises, names(d))

    if (length(colonnes_manquantes) > 0) {
      showNotification(
        paste(
          "Colonnes manquantes :",
          paste(colonnes_manquantes, collapse = ", ")
        ),
        type = "error",
        duration = NULL
      )
      return(NULL)
    }

    d[, Region := as.character(Region)]
    d[, Prefecture := as.character(Prefecture)]
    d[, Maladie := as.character(Maladie)]
    d[, Nombre_cas := as.numeric(Nombre_cas)]

    if ("Age" %in% names(d)) {
      d[, Groupe_age := ifelse(Age < 5, "< 5 ans", "5 ans et plus")]
    }

    donnees_actives(d)

    fichier_info(
      list(
        nom = input$fichier_excel$name,
        lignes = nrow(d),
        cols = ncol(d),
        heure = format(Sys.time(), "%H:%M:%S")
      )
    )

    showNotification(
      paste0("Données chargées : ", nrow(d), " lignes."),
      type = "message"
    )

    updateTabItems(session, "tabs", "dashboard")
  })

  output$statut_import <- renderUI({
    info <- fichier_info()

    if (is.null(info)) {
      span(style = "color:orange;", icon("exclamation-circle"), " Aucun fichier importé")
    } else {
      span(
        style = "color:lightgreen;",
        icon("check-circle"),
        paste0(" ", info$nom, " — ", info$lignes, " lignes — ", info$heure)
      )
    }
  })

  output$filtre_region <- renderUI({
    d <- donnees_actives()

    if (!"Region" %in% names(d)) {
      return(NULL)
    }

    selectInput(
      "f_region",
      "Région",
      choices = c("Toutes", sort(unique(d$Region))),
      selected = "Toutes"
    )
  })

  output$filtre_maladie <- renderUI({
    d <- donnees_actives()

    if (!"Maladie" %in% names(d)) {
      return(NULL)
    }

    selectInput(
      "f_maladie",
      "Maladie",
      choices = c("Toutes", sort(unique(d$Maladie))),
      selected = "Toutes"
    )
  })

  output$filtre_age <- renderUI({
    d <- donnees_actives()

    if (!"Groupe_age" %in% names(d)) {
      return(NULL)
    }

    selectInput(
      "f_age",
      "Groupe d'âge",
      choices = c("Tous", sort(unique(d$Groupe_age))),
      selected = "Tous"
    )
  })

  output$filtre_maladie_carte_reg <- renderUI({
    d <- donnees_actives()

    if (!"Maladie" %in% names(d)) {
      return(NULL)
    }

    selectInput(
      "f_mal_carte_reg",
      "Maladie à cartographier",
      choices = c("Toutes", sort(unique(d$Maladie))),
      selected = "Toutes"
    )
  })

  output$filtre_maladie_carte_pref <- renderUI({
    d <- donnees_actives()

    if (!"Maladie" %in% names(d)) {
      return(NULL)
    }

    selectInput(
      "f_mal_carte_pref",
      "Maladie à cartographier",
      choices = c("Toutes", sort(unique(d$Maladie))),
      selected = "Toutes"
    )
  })

  observeEvent(input$reset_filtres, {
    updateSelectInput(session, "f_region", selected = "Toutes")
    updateSelectInput(session, "f_maladie", selected = "Toutes")
    updateSelectInput(session, "f_age", selected = "Tous")
  })

  df_filtre <- reactive({
    d <- copy(donnees_actives())

    if (is.null(d) || nrow(d) == 0) {
      return(data.table())
    }

    region_sel <- input$f_region
    maladie_sel <- input$f_maladie
    age_sel <- input$f_age

    if (is.null(region_sel) || length(region_sel) == 0) {
      region_sel <- "Toutes"
    }

    if (is.null(maladie_sel) || length(maladie_sel) == 0) {
      maladie_sel <- "Toutes"
    }

    if (is.null(age_sel) || length(age_sel) == 0) {
      age_sel <- "Tous"
    }

    if (!is.na(region_sel) &&
        region_sel != "Toutes" &&
        "Region" %in% names(d)) {
      d <- d[Region == region_sel]
    }

    if (!is.na(maladie_sel) &&
        maladie_sel != "Toutes" &&
        "Maladie" %in% names(d)) {
      d <- d[Maladie == maladie_sel]
    }

    if (!is.na(age_sel) &&
        age_sel != "Tous" &&
        "Groupe_age" %in% names(d)) {
      d <- d[Groupe_age == age_sel]
    }

    d
  })

  agg_region_carte <- reactive({
    d <- copy(donnees_actives())

    if (!all(c("Region", "Nombre_cas") %in% names(d))) {
      return(data.table(Region = character(), Total = numeric()))
    }

    mal <- input$f_mal_carte_reg

    if (!is.null(mal) &&
        length(mal) > 0 &&
        !is.na(mal) &&
        mal != "Toutes" &&
        "Maladie" %in% names(d)) {
      d <- d[Maladie == mal]
    }

    d[, .(Total = sum(Nombre_cas, na.rm = TRUE)), by = Region]
  })

  agg_pref_carte <- reactive({
    d <- copy(donnees_actives())

    if (!all(c("Prefecture", "Nombre_cas") %in% names(d))) {
      return(data.table(Prefecture = character(), Total = numeric()))
    }

    mal <- input$f_mal_carte_pref

    if (!is.null(mal) &&
        length(mal) > 0 &&
        !is.na(mal) &&
        mal != "Toutes" &&
        "Maladie" %in% names(d)) {
      d <- d[Maladie == mal]
    }

    d[, .(Total = sum(Nombre_cas, na.rm = TRUE)), by = Prefecture]
  })

  output$vbox_total <- renderValueBox({
    d <- df_filtre()
    val <- if ("Nombre_cas" %in% names(d)) sum(d$Nombre_cas, na.rm = TRUE) else 0

    valueBox(
      format(val, big.mark = " "),
      "Total de cas",
      icon = icon("hospital"),
      color = "red"
    )
  })

  output$vbox_maladie <- renderValueBox({
    d <- df_filtre()

    if (!all(c("Maladie", "Nombre_cas") %in% names(d)) || nrow(d) == 0) {
      return(valueBox("—", "Maladie dominante", icon = icon("virus"), color = "yellow"))
    }

    top <- d[, .(Total = sum(Nombre_cas, na.rm = TRUE)), by = Maladie][order(-Total)][1]

    valueBox(
      format(top$Total, big.mark = " "),
      paste("Maladie dominante :", top$Maladie),
      icon = icon("virus"),
      color = "yellow"
    )
  })

  output$vbox_region <- renderValueBox({
    d <- df_filtre()

    if (!all(c("Region", "Nombre_cas") %in% names(d)) || nrow(d) == 0) {
      return(valueBox("—", "Région la plus touchée", icon = icon("map-marker-alt"), color = "blue"))
    }

    top <- d[, .(Total = sum(Nombre_cas, na.rm = TRUE)), by = Region][order(-Total)][1]

    valueBox(
      format(top$Total, big.mark = " "),
      paste("Région :", top$Region),
      icon = icon("map-marker-alt"),
      color = "blue"
    )
  })

  output$vbox_letalite <- renderValueBox({
    d <- df_filtre()
    n_regions <- if ("Region" %in% names(d)) uniqueN(d$Region) else 0

    valueBox(
      n_regions,
      "Régions surveillées",
      icon = icon("map"),
      color = "green"
    )
  })

  output$plot_region <- renderPlot({
    d <- df_filtre()

    if (!all(c("Region", "Nombre_cas") %in% names(d)) || nrow(d) == 0) {
      return(NULL)
    }

    cas <- d[, .(Total = sum(Nombre_cas, na.rm = TRUE)), by = Region][order(-Total)]

    ggplot(cas, aes(x = reorder(Region, Total), y = Total)) +
      geom_col(fill = "steelblue") +
      geom_text(aes(label = format(Total, big.mark = " ")), hjust = -0.2, size = 3.5) +
      coord_flip() +
      scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
      labs(x = NULL, y = "Nombre de cas", caption = "Auteur : MOUSSA FANTA KEITA") +
      theme_minimal(base_size = 13)
  })

  output$plot_maladie <- renderPlot({
    d <- df_filtre()

    if (!all(c("Maladie", "Nombre_cas") %in% names(d)) || nrow(d) == 0) {
      return(NULL)
    }

    cas <- d[, .(Total = sum(Nombre_cas, na.rm = TRUE)), by = Maladie][order(-Total)]

    ggplot(cas, aes(x = reorder(Maladie, Total), y = Total, fill = Maladie)) +
      geom_col(show.legend = FALSE) +
      geom_text(aes(label = format(Total, big.mark = " ")), hjust = -0.2, size = 3.5) +
      coord_flip() +
      scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
      labs(x = NULL, y = "Nombre de cas", caption = "Auteur : MOUSSA FANTA KEITA") +
      theme_minimal(base_size = 13)
  })

  output$plot_prefecture <- renderPlot({
    d <- df_filtre()

    if (!all(c("Prefecture", "Maladie", "Nombre_cas") %in% names(d)) || nrow(d) == 0) {
      return(NULL)
    }

    cas <- d[, .(Total = sum(Nombre_cas, na.rm = TRUE)), by = .(Region, Prefecture, Maladie)]

    ggplot(cas, aes(x = reorder(Prefecture, Total), y = Total, fill = Maladie)) +
      geom_col() +
      coord_flip() +
      facet_wrap(~Region, scales = "free_y") +
      scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
      labs(x = NULL, y = "Nombre de cas", caption = "Auteur : MOUSSA FANTA KEITA") +
      theme_minimal(base_size = 12)
  })

  output$carte_region <- renderLeaflet({
    dt <- agg_region_carte()

    shp_join <- left_join(
      shp_region,
      as.data.frame(dt),
      by = c("NOM" = "Region")
    )

    shp_join$Total[is.na(shp_join$Total)] <- 0

    pal <- colorNumeric("YlOrRd", domain = shp_join$Total, na.color = "#cccccc")

    leaflet(shp_join) %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      addPolygons(
        fillColor = ~pal(Total),
        fillOpacity = 0.75,
        color = "white",
        weight = 1.5,
        popup = ~paste0(
          "<b>", NOM, "</b><br>Total : <b>",
          format(Total, big.mark = " "),
          " cas</b><br>Auteur : MOUSSA FANTA KEITA"
        ),
        label = ~paste0(NOM, " : ", format(Total, big.mark = " "), " cas")
      ) %>%
      addLegend(
        pal = pal,
        values = ~Total,
        title = "Nombre de cas",
        position = "bottomright"
      )
  })

  output$carte_prefecture <- renderLeaflet({
    dt <- agg_pref_carte()

    shp_join <- left_join(
      shp_prefecture,
      as.data.frame(dt),
      by = c("NOM" = "Prefecture")
    )

    shp_join$Total[is.na(shp_join$Total)] <- 0

    pal <- colorNumeric("Blues", domain = shp_join$Total, na.color = "#cccccc")

    leaflet(shp_join) %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      addPolygons(
        fillColor = ~pal(Total),
        fillOpacity = 0.75,
        color = "white",
        weight = 1,
        popup = ~paste0(
          "<b>", NOM, "</b><br>Total : <b>",
          format(Total, big.mark = " "),
          " cas</b><br>Auteur : MOUSSA FANTA KEITA"
        ),
        label = ~paste0(NOM, " : ", format(Total, big.mark = " "), " cas")
      ) %>%
      addLegend(
        pal = pal,
        values = ~Total,
        title = "Nombre de cas",
        position = "bottomright"
      )
  })

  output$table_donnees <- renderDT({
    d <- df_filtre()

    if (is.null(d) || nrow(d) == 0) {
      return(
        datatable(
          data.frame(Message = "Aucune donnée disponible"),
          rownames = FALSE
        )
      )
    }

    datatable(
      d,
      options = list(pageLength = 15, scrollX = TRUE),
      rownames = FALSE,
      filter = "top"
    )
  })

  output$telecharger <- downloadHandler(
    filename = function() {
      paste0("donnees_filtrees_", Sys.Date(), ".csv")
    },
    content = function(file) {
      write.csv(df_filtre(), file, row.names = FALSE)
    }
  )
}

shinyApp(ui = ui, server = server)
