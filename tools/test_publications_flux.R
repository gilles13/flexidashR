# Depuis la racine du package après devtools::load_all().
(function() {
  stopifnot("flux" %in% publication_modeles())
  m = publication_template("flux")
  stopifnot(!any(m$type == "texte"), nrow(m) == 7L)
  dossier = tempfile("flexidashR-flux-")
  dir.create(dossier)
  png = file.path(dossier, "figure.png")
  (function() {
    grDevices::png(png, width = 900, height = 500)
    id = grDevices::dev.cur()
    on.exit(if (id %in% grDevices::dev.list()) grDevices::dev.off(id))
    graphics::barplot(c(15, 20, 32, 45), names.arg = 2021:2024, col = "#267b9a")
  })()
  # Un seul corps, plusieurs titres, paragraphes longs et gras.
  texte = htmltools::tagList(lapply(seq_len(110), function(i)
    htmltools::tagList(
      if (i %% 10L == 1L) htmltools::tags$h2(paste("Section", i)),
      htmltools::tags$p(paste("Début", i), paste(rep(
        "La répartition des activités varie suivant les caractéristiques des territoires.", 6),
        collapse = " "), htmltools::tags$b(paste("Fin", i))))))
  ctn = list(titre = "Une étude fictive", chapo = "Test du texte continu.",
    texte = texte, figure1 = png, figure2 = NULL,
    encadre1 = "Encadré de test.")
  fichiers = vapply(1:3, function(n) {
    f = file.path(dossier, paste0("flux-", n, ".html"))
    publication_html("flux", ctn, file = f, ncol = n, brouillon = FALSE)
    h = paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
    stopifnot(grepl('data-flux="true"', h, fixed = TRUE),
      grepl('id="pub-flux-source"', h, fixed = TRUE),
      grepl('data-case="figure1"', h, fixed = TRUE),
      !grepl('data-case="figure2"', h, fixed = TRUE))
    f
  }, character(1))
  publication_sauver_template(m, file.path(dossier, "flux.csv"))
  f = file.path(dossier, "flux-csv.html")
  publication_html(file.path(dossier, "flux.csv"), ctn, file = f, flux = TRUE)
  print(fichiers)
  browseURL(fichiers[3])
  message("Dans le navigateur : vérifier la présence de Fin 110, les pages ajoutées, la grille et l'impression.")
})()
