# À exécuter depuis la racine du package après devtools::load_all().
# Les quatre documents de test sont écrits dans un sous-dossier temporaire.
(function() {
  modeles = c("analyses", "deux_colonnes", "graphiques", "modulaire")
  stopifnot(all(modeles %in% publication_modeles()))
  maquettes = lapply(modeles, publication_template)
  stopifnot(all(vapply(maquettes, function(m) nrow(m) == 24L &&
    length(unique(m$page)) == 4L, logical(1))),
    all(vapply(maquettes, function(m) setequal(m$case, maquettes[[1]]$case), logical(1))))
  erreur = function(x) inherits(try(x, silent = TRUE), "try-error")
  m = maquettes[[1]]
  invalide = m
  invalide$x[1] = 12L
  stopifnot(erreur(publication_template(invalide)))
  invalide = rbind(m, m[1, ])
  invalide$case[nrow(invalide)] = "collision"
  stopifnot(erreur(publication_template(invalide)))
  stopifnot(erreur(publication_html(m, list(inexistante = "Test"))))
  dossier = tempfile("flexidashR-publication-")
  dir.create(dossier)
  csv = file.path(dossier, "personnalise.csv")
  publication_sauver_template(m, csv)
  stopifnot(identical(publication_template(csv), m))
  # Figure PNG : données entièrement fictives.
  png = file.path(dossier, "secteurs.png")
  (function() {
    grDevices::png(png, width = 1050, height = 650, res = 150)
    id = grDevices::dev.cur()
    on.exit(if (id %in% grDevices::dev.list()) grDevices::dev.off(id))
    graphics::par(mar = c(5, 4, 1, 1), las = 1)
    graphics::barplot(c(39, 26, 19, 16), col = "#217b83", ylim = c(0, 45),
      names.arg = c("Accueil", "Loisirs", "Commerce", "Autres"), ylab = "Part (%)")
  })()
  # Figure SVG locale, sans dépendance de rendu.
  svg = file.path(dossier, "repartition.svg")
  writeLines(c(
    '<svg xmlns="http://www.w3.org/2000/svg" width="600" height="280" viewBox="0 0 600 280">',
    '<rect width="600" height="280" fill="white"/>',
    '<g font-family="Arial" font-size="16" fill="#26363e">',
    '<text x="10" y="21">Répartition fictive (%)</text>',
    '<text x="10" y="68">Littoral</text><text x="10" y="124">Agglomérations</text>',
    '<text x="10" y="180">Arrière-pays</text><text x="10" y="236">Montagne</text>',
    '<rect x="145" y="45" width="378" height="30" fill="#217b83"/><text x="530" y="66">54</text>',
    '<rect x="145" y="101" width="196" height="30" fill="#217b83"/><text x="348" y="122">28</text>',
    '<rect x="145" y="157" width="84" height="30" fill="#217b83"/><text x="236" y="178">12</text>',
    '<rect x="145" y="213" width="42" height="30" fill="#217b83"/><text x="194" y="234">6</text>',
    '</g></svg>'), svg, useBytes = TRUE)
  # ggplot facultatif : sinon un second tracé base R.
  courbe = file.path(dossier, "courbe.png")
  serie = data.frame(annee = 2019:2024, indice = c(100, 70, 78, 95, 108, 112))
  if (requireNamespace("ggplot2", quietly = TRUE)) {
    courbe = ggplot2::ggplot(serie, ggplot2::aes(x = annee, y = indice)) +
      ggplot2::geom_line(colour = "#217b83", linewidth = 1) +
      ggplot2::geom_point(colour = "#217b83") +
      ggplot2::theme_minimal() + ggplot2::labs(x = NULL, y = "Indice")
  } else {
    (function() {
      grDevices::png(courbe, width = 1050, height = 650, res = 150)
      id = grDevices::dev.cur()
      on.exit(if (id %in% grDevices::dev.list()) grDevices::dev.off(id))
      graphics::par(mar = c(4, 4, 1, 1), las = 1)
      graphics::plot(serie$annee, serie$indice, type = "b", lwd = 2,
                     col = "#217b83", xlab = "", ylab = "Indice")
    })()
  }
  fig = function(x, titre) publication_figure(x, titre = titre,
        source = "Données simulées.", note = "Exemple sans valeur statistique réelle.",
        alt = titre)
  texte = function(titre, texte) htmltools::tagList(
    htmltools::tags$h3(titre), htmltools::tags$p(texte))
  ctn = list(
    titre = "L’emploi touristique : portrait d’un territoire",
    chapo = "Ce dossier présente des données entièrement fictives. Il illustre plusieurs mises en page éditoriales d’une même analyse. Les figures, les textes et les sources sont injectés dans des cases nommées.",
    texte1 = texte("Une économie de services", "L’accueil concentre 39 % des emplois du scénario. Les loisirs représentent 26 % du total."),
    figure1 = fig(png, "Emploi par activité"),
    texte2 = texte("Les commerces", "Les commerces représentent 19 % du total."),
    texte3 = texte("Les autres services", "Les autres activités regroupent 16 % des emplois."),
    intertitre2 = "Des disparités territoriales",
    texte4 = texte("Une concentration", "Le littoral représente 54 % du total fictif."),
    figure2 = fig(svg, "Répartition par zone"),
    texte5 = texte("Les agglomérations", "Elles rassemblent 28 % des emplois."),
    texte6 = texte("L’arrière-pays", "Il représente 12 % du total."),
    tableau1 = htmltools::tags$table(
      htmltools::tags$thead(htmltools::tags$tr(htmltools::tags$th("Zone"), htmltools::tags$th("Part (%)"))),
      htmltools::tags$tbody(lapply(seq_len(4L), function(i) htmltools::tags$tr(
        htmltools::tags$td(c("Littoral", "Agglomérations", "Arrière-pays", "Montagne")[i]),
        htmltools::tags$td(c(54, 28, 12, 6)[i]))))),
    encadre1 = texte("Lecture", "La somme des parts des quatre zones est égale à 100 %."),
    intertitre3 = "Une reprise de l’activité",
    texte7 = texte("2020", "L’indice fictif passe de 100 à 70."),
    texte8 = texte("2021–2023", "La série se redresse progressivement."),
    texte9 = texte("2024", "L’indice atteint 112, soit +12 % depuis 2019."),
    figure3 = fig(courbe, "Évolution de l’emploi"),
    figure4 = fig(svg, "Rappel de la répartition"),
    intertitre4 = "Sources et méthodologie",
    definitions = texte("Définitions", "Un indice base 100 rapporte une valeur à celle de la période de référence. Une part rapporte une catégorie au total."),
    sources = texte("Sources", "Exemples inventés pour flexidashR."),
    methodes = texte("Méthodes", "Les maquettes organisent les mêmes contenus dans des cases de dimensions différentes."),
    bibliographie = texte("Documentation", "La maquette ne reproduit aucune donnée statistique réelle.")
  )
  stopifnot(setequal(names(ctn), m$case))
  stopifnot(erreur(publication_figure(file.path(dossier, "absent.svg"))))
  # Le rendu de chaque maquette depuis le même contenu doit produire 4 pages.
  fichiers = vapply(modeles, function(nom) {
    fichier = file.path(dossier, paste0(nom, ".html"))
    publication_html(nom, ctn, file = fichier, brouillon = FALSE,
                      collection = "Cahiers statistiques", numero = 1,
                      date = "Décembre 2026", rubrique = "EMPLOI")
    code = paste(readLines(fichier, encoding = "UTF-8", warn = FALSE), collapse = "\n")
    stopifnot(file.exists(fichier), grepl('id="page-4"', code, fixed = TRUE),
              grepl("data:image/png", code, fixed = TRUE),
              grepl("data:image/svg+xml", code, fixed = TRUE),
              grepl('data-case="figure1"', code, fixed = TRUE))
    fichier
  }, character(1))
  message("Tests réussis. Vérifier visuellement les quatre maquettes et l'impression :")
  print(fichiers)
  browseURL(fichiers[1])
})()
