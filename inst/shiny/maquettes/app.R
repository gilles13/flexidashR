library(shiny)
source("R/maquette.R", local = TRUE)
config = charger_collections()
profils = config$profils
id0 = profils$id[1]

ui = fluidPage(
  tags$head(tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
            tags$link(rel = "stylesheet", href = "app.css"),
            tags$script(src = "app.js")),
  tags$header(class = "topbar",
    tags$div(class = "brand", tags$strong("flexidashR"), tags$span(" / Atelier de maquettes")),
    tags$div(class = "top-actions",
      actionButton("annuler", "Annuler", class = "btn-quiet"),
      downloadButton("demo", "Publication de test"),
      downloadButton("export", "Exporter le CSV", class = "btn-export"))),
  tags$main(class = "atelier",
    tags$aside(class = "outils",
      tags$h2("Collection"),
      selectInput("collection", NULL, setNames(profils$id, profils$libelle),
                  selected = id0, selectize = FALSE),
      textOutput("infos"),
      tags$hr(),
      tags$h2("Ajouter une réservation"),
      selectInput("type_new", "Type de case", types, selected = "figure", selectize = FALSE),
      actionButton("ajouter", "Ajouter automatiquement", class = "btn-primary full"),
      tags$p(class = "aide", "Ou dessine un rectangle dans une zone libre de la page. Les zones libres sont réservées au texte continu."),
      tags$hr(),
      tags$h2("Fichiers"),
      fileInput("import", "Importer une maquette CSV", accept = c(".csv", "text/csv"),
                buttonLabel = "Parcourir", placeholder = "Aucun fichier"),
      textInput("nom_fichier", "Nom du template", value = id0),
      actionButton("reset", "Repartir du socle", class = "btn-quiet full"),
      tags$hr(),
      tags$h2("Légende"),
      tags$div(class = "legende",
        lapply(list(c("socle","Socle obligatoire"), c("figure","Figure / tableau"),
                    c("encadre_bleu","Encadré"), c("sources","Sources"),
                    c("methode","Méthode"), c("definitions","Définitions"),
                    c("en_savoir_plus","Pour en savoir plus")), function(x)
          tags$div(tags$i(class = paste0("swatch t-", x[1])), x[2])))),
    tags$section(class = "composition",
      tags$div(class = "pagebar",
        tags$div(id = "page-tabs", role = "tablist"),
        tags$div(class = "zoom", tags$span("Zoom"),
                 tags$input(id = "zoom-range", type = "range", min = 60, max = 140,
                            value = 100, step = 10))),
      tags$div(class = "surface",
        tags$div(id = "paper", class = "paper",
          tags$div(id = "page-label", class = "page-label"),
          tags$div(id = "canvas", class = "canvas", tabindex = 0,
            tags$div(id = "guides", class = "guides"),
            tags$div(id = "cases", class = "cases"),
            tags$div(id = "ghost", class = "ghost")))),
      tags$div(class = "status", textOutput("status"), tags$span("Glisser pour déplacer · poignée pour redimensionner"))),
    tags$aside(class = "inspecteur",
      tags$h2("Case sélectionnée"),
      textOutput("selection_info"),
      textInput("nom_case", "Identifiant", value = ""),
      selectInput("type_case", "Type", types, selectize = FALSE),
      tags$div(class = "coord",
        numericInput("edit_page", "Page", 1, min = 1, step = 1),
        numericInput("edit_ncol", "Colonnes internes", 1, min = 1, max = 3, step = 1),
        numericInput("edit_x", "X · colonne", 1, min = 1, max = 12, step = 1),
        numericInput("edit_y", "Y · ligne", 1, min = 1, step = 1),
        numericInput("edit_w", "Largeur", 4, min = 1, max = 12, step = 1),
        numericInput("edit_h", "Hauteur", 12, min = 1, step = 1)),
      actionButton("appliquer", "Appliquer", class = "btn-primary full"),
      actionButton("supprimer", "Supprimer la case", class = "btn-danger-soft full"),
      tags$hr(),
      tags$h2("Cases de la page"),
      tags$div(id = "liste-cases", class = "liste-cases"),
      tags$hr(),
      tags$details(tags$summary("Code R d'intégration"), verbatimTextOutput("code_r"))))
)

server = function(input, output, session) {
  rv = reactiveValues(id = id0, page = 1L, m = config$socles[[id0]],
                      selection = NULL, cache = list(), histoire = list(), rafraichir = NULL)
  profil = reactive(profils[match(rv$id, profils$id), , drop = FALSE])
  socle = reactive(config$socles[[rv$id]])
  erreur = function(e) showNotification(conditionMessage(e), type = "error", duration = 7)
  commit = function(m, selection = NULL, page = NULL) {
    m = valider(m, profil(), socle())
    rv$histoire = tail(c(rv$histoire, list(rv$m)), 30)
    rv$m = m
    rv$selection = if (!is.null(selection) && selection %in% m$case) selection else NULL
    if (!is.null(page)) rv$page = page
    invisible(TRUE)
  }
  observeEvent(input$collection, {
    if (identical(input$collection, rv$id)) return()
    rv$cache[[rv$id]] = rv$m
    rv$id = input$collection
    rv$m = if (is.null(rv$cache[[rv$id]])) socle() else rv$cache[[rv$id]]
    rv$page = 1L
    rv$selection = NULL
    rv$histoire = list()
    updateTextInput(session, "nom_fichier", value = rv$id)
  }, ignoreInit = TRUE)
  observeEvent(input$choix_page, {
    if (!identical(input$choix_page$collection, rv$id)) return()
    p = as.integer(input$choix_page$page)
    if (length(p) != 1L || is.na(p) || p < 1L || p > profil()$pages) return()
    rv$page = p
    rv$selection = NULL
  })
  observeEvent(input$choix_case, {
    z = input$choix_case
    if (!identical(z$collection, rv$id) || !identical(as.integer(z$page), rv$page)) return()
    rv$selection = if (z$case %in% rv$m$case[rv$m$page == rv$page]) z$case else NULL
  })
  ajouter = function(r) {
    type = input$type_new
    nom = nouveau_nom(rv$m, type)
    ligne = data.frame(page = rv$page, case = nom, x = r$x, y = r$y,
                       w = r$w, h = r$h, type = type, ncol = 1L)
    commit(rbind(rv$m, ligne), nom)
  }
  observeEvent(input$ajouter, {
    tryCatch({
      r = case_libre(rv$m, profil(), rv$page)
      if (is.null(r)) stop("Pas de case libre de 12 lignes. Dessine une zone plus petite.")
      ajouter(r)
    }, error = erreur)
  })
  observeEvent(input$dessin, {
    d = input$dessin
    if (!identical(d$collection, rv$id) || !identical(as.integer(d$page), rv$page)) return()
    tryCatch({
      if (identical(d$action, "new")) {
        ajouter(d)
      } else {
        i = match(d$case, rv$m$case)
        if (is.na(i) || rv$m$page[i] != rv$page || d$case %in% socle()$case)
          stop("Cette case ne peut pas être déplacée.")
        m = rv$m
        for (n in c("x", "y", "w", "h")) m[i, n] = d[[n]]
        commit(m, d$case)
      }
    }, error = erreur, finally = { rv$rafraichir = Sys.time() })
  })
  observe({
    m = rv$m
    i = match(rv$selection, m$case)
    if (!length(i) || is.na(i)) return()
    r = m[i, ]
    updateTextInput(session, "nom_case", value = r$case)
    updateSelectInput(session, "type_case", selected = r$type)
    for (n in c("page", "ncol", "x", "y", "w", "h"))
      updateNumericInput(session, paste0("edit_", n), value = r[[n]])
  })
  observeEvent(input$appliquer, {
    tryCatch({
      i = match(rv$selection, rv$m$case)
      if (!length(i) || is.na(i) || rv$selection %in% socle()$case) stop("Sélectionne une case modifiable.")
      m = rv$m
      m$case[i] = input$nom_case
      m$type[i] = input$type_case
      for (n in c("page", "x", "y", "w", "h", "ncol")) {
        v = input[[paste0("edit_", n)]]
        if (is.null(v) || length(v) != 1L) stop("Coordonnées incomplètes.")
        m[i, n] = v
      }
      commit(m, input$nom_case, as.integer(input$edit_page))
    }, error = erreur)
  })
  observeEvent(input$supprimer, {
    tryCatch({
      if (is.null(rv$selection) || rv$selection %in% socle()$case) stop("Case obligatoire ou non sélectionnée.")
      commit(rv$m[rv$m$case != rv$selection, , drop = FALSE])
    }, error = erreur)
  })
  observeEvent(input$annuler, {
    n = length(rv$histoire)
    if (!n) return()
    rv$m = rv$histoire[[n]]
    rv$histoire = head(rv$histoire, -1)
    rv$selection = NULL
  })
  observeEvent(input$reset, {
    showModal(modalDialog(title = "Repartir du socle ?",
      "Les réservations ajoutées seront supprimées. Tu pourras annuler cette action.",
      footer = tagList(modalButton("Conserver"), actionButton("reset_ok", "Réinitialiser", class = "btn-danger"))))
  })
  observeEvent(input$reset_ok, {
    removeModal()
    commit(socle(), page = 1L)
  })
  observeEvent(input$import, {
    tryCatch({
      m = lire_csv(input$import$datapath)
      commit(m, page = 1L)
      updateTextInput(session, "nom_fichier", value = tools::file_path_sans_ext(input$import$name))
      showNotification("Maquette importée.", type = "message")
    }, error = erreur)
  })
  output$infos = renderText({
    sprintf("%d pages · %d × 12 · %d colonnes de texte",
            profil()$pages, profil()$lignes, profil()$ncol)
  })
  output$selection_info = renderText({
    if (is.null(rv$selection)) "Clique sur une case pour la modifier."
    else if (rv$selection %in% socle()$case) "Case obligatoire, définie dans le socle."
    else "Coordonnées exactes, en unités de grille."
  })
  output$status = renderText({
    m = rv$m[rv$m$page == rv$page, , drop = FALSE]
    libres = 100 * (1 - sum(m$w * m$h) / (12 * profil()$lignes))
    sprintf("Page %d · %d réservations · %.0f %% libre pour le texte", rv$page, nrow(m), libres)
  })
  observe({
    rv$rafraichir
    p = profil()
    m = rv$m[rv$m$page == rv$page, , drop = FALSE]
    cases = lapply(seq_len(nrow(m)), function(i) {
      r = as.list(m[i, ])
      r$locked = r$case %in% socle()$case
      r
    })
    session$sendCustomMessage("maquette", list(collection = rv$id, page = rv$page,
      pages = p$pages, lignes = p$lignes, unite = 12L / p$ncol, ncol = p$ncol,
      selected = rv$selection, cases = cases, undo = length(rv$histoire) > 0L))
  })
  nom = reactive({
    n = gsub("[^A-Za-z0-9_-]", "_", input$nom_fichier)
    if (!length(n) || !nzchar(n)) rv$id else n
  })
  output$export = downloadHandler(
    filename = function() paste0(nom(), ".csv"),
    content = function(file) {
      m = valider(rv$m, profil(), socle())
      write.table(m, file, sep = ";", row.names = FALSE, col.names = TRUE,
                  quote = FALSE, fileEncoding = "UTF-8")
    },
    contentType = "text/csv"
  )
  output$demo = downloadHandler(
  filename = function() paste0(nom(), "_test.html"),
  content = function(file) {
    p = profil()
    contenus = flexidashR::remplir_maquette(
      rv$m,
      lignes = p$lignes,
      ncol = p$ncol,
      pages_min = p$pages,
      collection = p$libelle,
      remplissage_flux = 1
    )
    tmp = tempfile(fileext = ".html")
    on.exit(unlink(tmp))
    flexidashR::publication_html(
      template = rv$m,
      contenus = contenus,
      file = tmp,
      lignes = p$lignes,
      ncol = p$ncol,
      pages_min = p$pages,
      flux = TRUE,
      brouillon = FALSE,
      css_file = system.file(
        "assets", p$css,
        package = "flexidashR"
      )
    )
    file.copy(tmp, file, overwrite = TRUE)
  }
  )
  output$code_r = renderText({
    p = profil()
    sprintf(paste0("publication_html(\n  template = \"%s.csv\",\n  contenus = list(),\n",
                   "  flux = TRUE,\n  lignes = %d, ncol = %d,\n  pages_min = %d,\n",
                   "  theme = \"%s\",\n  css_file = system.file(\n    \"assets\", \"%s\",\n    package = \"flexidashR\"),\n  brouillon = TRUE\n)"),
            nom(), p$lignes, p$ncol, p$pages, p$theme, p$css)
  })
}
shinyApp(ui, server)
