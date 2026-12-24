#' Remplir automatiquement une maquette de publication avec des données fictives
#'
#' @description Génère une liste de contenus directement utilisable par
#'   [publication_html()]. Le nombre de caractères est estimé à partir de
#'   la géométrie des cases, des tailles de police et de l'interligne.
#'   Les figures et tableaux présentent des données simulées ; le texte
#'   provient de lorem. Les logos réels sont fournis par l'utilisateur
#'   ou recherchés parmi les assets connus du package.
#' @param template Nom d'une maquette installée, chemin CSV ou data.frame.
#' @param lignes Nombre de lignes de la grille verticale.
#' @param ncol Nombre de colonnes du texte continu (1 à 3).
#' @param pages_min Nombre minimal de pages. NULL utilise la dernière page du CSV.
#' @param flux Activer le remplissage des zones libres par du texte continu.
#' @param images Vecteur ou liste nommé de chemins locaux PNG, SVG, JPEG,
#'   GIF ou WebP, par exemple c(logo1 = "logo.png", logo2 = "bandeau.png",
#'   figure1 = "graphique.svg"). Les images nommées remplacent les visuels fictifs.
#' @param collection Libellé de la collection dans le bandeau.
#' @param titre Titre fictif de la publication.
#' @param taille_boites,taille_texte,taille_chapo Tailles de police en points.
#' @param interligne Interligne des encadrés, multiplicateur sans unité.
#' @param espacement Espacement des paragraphes et des puces, en millimètres.
#' @param remplissage,remplissage_flux Fractions de la capacité géométrique
#'   à utiliser (0 à 1). Diminuer ces valeurs en cas de débordement.
#' @param largeur_mm,hauteur_mm Largeur et hauteur utiles de la grille en mm.
#'   Les valeurs par défaut correspondent au CSS analyse159 (A4).
#' @param gouttiere_mm Espacement horizontal entre unités de la grille.
#' @param graine Graine facultative, pour reproduire les données simulées.
#' @details Le calcul est une approximation : la largeur réelle des lettres,
#'   les retours à la ligne, les titres et les règles CSS influencent le rendu.
#'   Les marques et coordonnées réglementaires ne sont pas inventées :
#'   les logos locaux sont intégrés lorsqu'ils existent, sinon des visuels
#'   neutres sont utilisés. Les autres informations sont des placeholders.
#' @return Liste nommée des contenus. L'attribut "capacites" donne le
#'   nombre de caractères estimé et généré par case.
#' @family publication
#' @export
#' @examples
#' \dontrun{
#' ctn = remplir_maquette("analyseGF.csv", graine = 42)
#' attr(ctn, "capacites")
#' publication_html("analyseGF.csv", ctn, lignes = 96,
#'                  ncol = 3, flux = TRUE, pages_min = 4)
#' }
remplir_maquette = function(template, lignes = 96L, ncol = 3L,
                            pages_min = NULL, flux = TRUE, images = NULL,
                            collection = "Insee Analyses",
                            titre = "Une \u00e9tude statistique : illustration d'une maquette",
                            taille_boites = 7, taille_texte = 8.7,
                            taille_chapo = 10.4, interligne = 1.15,
                            espacement = 0.8, remplissage = 0.82,
                            remplissage_flux = 0.86,
                            largeur_mm = 180, hauteur_mm = 274.8,
                            gouttiere_mm = 2.5, graine = NULL) {
  if (!requireNamespace("lorem", quietly = TRUE))
    stop("Installer lorem : install.packages('lorem').", call. = FALSE)
  positif = function(x) is.numeric(x) && length(x) == 1L &&
    is.finite(x) && x > 0
  stopifnot(positif(lignes), lignes == floor(lignes),
            positif(ncol), ncol %in% 1:3,
            positif(taille_boites), positif(taille_texte), positif(taille_chapo),
            positif(interligne), positif(largeur_mm), positif(hauteur_mm),
            is.numeric(espacement), length(espacement) == 1L, is.finite(espacement), espacement >= 0,
            is.numeric(gouttiere_mm), length(gouttiere_mm) == 1L, is.finite(gouttiere_mm),
            gouttiere_mm >= 0, largeur_mm > 11*gouttiere_mm,
            positif(remplissage), remplissage <= 1,
            positif(remplissage_flux), remplissage_flux <= 1,
            is.logical(flux), length(flux) == 1L, !is.na(flux))
  m = publication_template(template, lignes = lignes)
  if (flux && ("texte" %in% m$case || any(m$type == "texte")))
    stop("En mode flux, utiliser un CSV sans r\u00e9servation de type texte.", call. = FALSE)
  np = max(m$page)
  if (!is.null(pages_min)) {
    stopifnot(positif(pages_min), pages_min == floor(pages_min))
    np = max(np, pages_min)
  }
  if (!is.null(graine)) {
    ancienne = if (exists(".Random.seed", .GlobalEnv, inherits = FALSE))
      get(".Random.seed", .GlobalEnv) else NULL
    on.exit(if (is.null(ancienne)) {
      if (exists(".Random.seed", .GlobalEnv, inherits = FALSE))
        rm(".Random.seed", envir = .GlobalEnv)
    } else assign(".Random.seed", ancienne, envir = .GlobalEnv), add = TRUE)
    set.seed(graine)
  }

  # Unité de grille physique. Seules les gouttières horizontales sont non nulles.
  largeur = function(w) w * (largeur_mm - 11*gouttiere_mm)/12 + (w-1)*gouttiere_mm
  hauteur = function(h) h * hauteur_mm/lignes
  capacite = function(w, h, taille, leading, marge = 2.5, titre_mm = 0,
                      col = 1L, facteur = remplissage, puces = FALSE) {
    l = (largeur(w) - 2*marge - (col-1)*3)/col - (if (puces) 4 else 0)
    ht = hauteur(h) - 2*marge - titre_mm
    .pub_demo_capacite(l, ht, taille, leading, col, facteur,
                       espacement = espacement, cible = if (puces) 95L else 210L)
  }
  if (!is.null(images)) {
    images = unlist(images, use.names = TRUE)
    if (!is.character(images) || is.null(names(images)) ||
        anyNA(names(images)) || any(!nzchar(names(images))) ||
        anyDuplicated(names(images)) || anyNA(images) ||
        any(!file.exists(images) | dir.exists(images)))
      stop("images doit contenir des chemins locaux existants, \u00e0 noms uniques.", call. = FALSE)
    if (length(setdiff(names(images), m$case)))
      stop("Images associ\u00e9es \u00e0 des cases inconnues : ",
           paste(setdiff(names(images), m$case), collapse = ", "), call. = FALSE)
  }
  dossier = tempfile("maquette-fictive-")
  dir.create(dossier)
  on.exit(unlink(dossier, recursive = TRUE), add = TRUE)
  # Rechercher quelques noms conventionnels dans inst/assets, si disponibles.
  assets = system.file("assets", package = "flexidashR")
  fichiers = if (nzchar(assets)) list.files(assets, recursive = TRUE,
                                             full.names = TRUE) else character()
  trouver = function(noms) {
    i = match(tolower(noms), tolower(basename(fichiers)))
    i = i[!is.na(i)]
    if (length(i)) fichiers[i[1L]] else NULL
  }
  logo1 = trouver(c("logo_insee.svg", "logo_insee.png", "logo_insee.webp"))
  logo2 = trouver(c("image_bandeau.png", "image_bandeau.svg",
                    "visuel_carre.png", "logo2.png", "bandeau.png"))
  image_locale = function(nom) {
    if (nom %in% names(images)) return(unname(images[nom]))
    if (nom == "logo1") return(logo1)
    if (nom == "logo2") return(logo2)
    if (nom == "pied_logo") {
      if ("logo1" %in% names(images)) return(unname(images["logo1"]))
      return(logo1)
    }
    NULL
  }
  tags = htmltools::tags
  note_types = c("sources", "methode", "definitions", "en_savoir_plus", "encadre_bleu")
  ctn = vector("list", nrow(m))
  names(ctn) = m$case
  diag = data.frame(page = m$page, case = m$case, type = m$type,
                    capacite = NA_integer_, caracteres = NA_integer_)
  for (i in seq_len(nrow(m))) {
    r = m[i, ]; nom = r$case; type = r$type
    img = image_locale(nom)
    if (type == "figure") {
      if (is.null(img))
        img = .pub_demo_svg(dossier, nom, graphique = TRUE,
                           ratio = largeur(r$w)/max(10, hauteur(r$h)-10))
      ctn[[nom]] = publication_figure(img, titre = "R\u00e9partition simul\u00e9e par cat\u00e9gorie",
                                   source = "Donn\u00e9es fictives - maquette", fit = "contain")
    } else if (nom == "partenaires_titre") {
      ctn[[nom]] = "En partenariat avec :"
    } else if (!is.null(img) || grepl("^(logo[0-9]*|partenaire[s0-9]*|pied_logo|pied_qr)$", nom)) {
      if (is.null(img)) img = .pub_demo_svg(dossier, nom,
        ratio = largeur(r$w)/max(1, hauteur(r$h)))
      ctn[[nom]] = .pub_demo_image(img, nom)
    } else if (nom == "bandeau") {
      ctn[[nom]] = paste0(collection, " \u2022 n\u00b0 XXX \u2022 Publication fictive")
    } else if (nom == "titre") {
      ctn[[nom]] = titre
    } else if (grepl("^pied_", nom)) {
      lignes_pied = switch(nom,
        pied_adresse = c("Adresse", "Coordonn\u00e9es de la r\u00e9daction"),
        pied_direction = c("Direction", "Responsable de publication"),
        pied_contact = c("Contact", "Service de documentation"),
        pied_issn = c("ISSN : XXXX-XXXX", "Maquette fictive"),
        paste("Page", r$page))
      ctn[[nom]] = tags$div(lapply(lignes_pied, function(x) tags$p(x)))
    } else if (type %in% c("titre", "intertitre")) {
      ctn[[nom]] = "Un intertitre de d\u00e9monstration"
    } else if (type == "tableau") {
      nr = max(1L, min(12L, floor((hauteur(r$h)-5)/4)-1L))
      ctn[[nom]] = tags$table(
        tags$thead(tags$tr(tags$th("Cat\u00e9gorie"), tags$th("Valeur fictive"))),
        tags$tbody(lapply(seq_len(nr), function(j)
          tags$tr(tags$td(paste("Groupe", j)), tags$td(sample.int(1000L, 1))))))
    } else {
      est_note = type %in% note_types
      est_pesp = type == "en_savoir_plus"
      taille = if (type == "chapo") taille_chapo else taille_boites
      leading = if (type == "chapo") 1.24 else interligne
      n = capacite(r$w, r$h, taille, leading,
                  marge = if (type == "chapo") 3 else 2.5,
                  titre_mm = if (est_note) 7 else 0,
                  col = if (type == "chapo") 1L else r$ncol,
                  puces = est_pesp)
      p = .pub_demo_paragraphes(n, if (est_pesp) 95L else 210L)
      contenu = .pub_demo_bloc(p, taille, leading, espacement, puces = est_pesp)
      ctn[[nom]] = if (est_note) publication_encadre(texte = contenu) else contenu
      diag$capacite[i] = n
      diag$caracteres[i] = nchar(paste(p, collapse = " "))
    }
  }

  if (flux) {
    # Calculer les rectangles libres dans chaque colonne de texte, et non
    # seulement la surface totale : les fragments trop courts sont inutilisables.
    unite = 12L/ncol
    n = 0L
    for (page in seq_len(np)) {
      occ = matrix(FALSE, nrow = lignes, ncol = 12)
      for (i in which(m$page == page)) {
        rr = seq.int(m$y[i], length.out = m$h[i])
        cc = seq.int(m$x[i], length.out = m$w[i])
        occ[rr, cc] = TRUE
      }
      for (j in seq_len(ncol)) {
        cc = seq.int((j-1)*unite+1L, length.out = unite)
        nb = rowSums(occ[, cc, drop = FALSE])
        if (any(nb > 0 & nb < unite))
          stop("Page ", page, " : r\u00e9servations non align\u00e9es sur les colonnes du flux.",
               call. = FALSE)
        rr = rle(nb == 0L)
        for (h in rr$lengths[rr$values])
          n = n + .pub_demo_capacite(largeur(unite)-2, hauteur(h)-1,
                                    taille_texte, 1.28, 1L, remplissage_flux,
                                    espacement = 1.8, cible = 430L)
      }
    }
    p = .pub_demo_paragraphes(n, 430L)
    # Pas de classe sur le conteneur : le moteur de flux sait le déplier.
    ctn["texte"] = list(.pub_demo_bloc(p, taille_texte, 1.28, NULL))
    diag = rbind(diag, data.frame(page = NA_integer_, case = "texte",
      type = "flux", capacite = n, caracteres = nchar(paste(p, collapse = " "))))
  }
  attr(ctn, "capacites") = diag
  ctn
}

#' Estimer la capacité d'une zone de texte
#' @keywords internal
#' @noRd
.pub_demo_capacite = function(l, h, taille, interligne, ncol = 1L, facteur = 0.82,
                               espacement = 0, cible = 210L) {
  em = taille * 25.4/72
  if (l <= 0 || h <= 0) return(0L)
  # Arial : approximation de 0,52 em par caractère moyen.
  caracteres_ligne = floor(l/(0.52*em))
  if (caracteres_ligne < 1L) return(0L)
  # Amortir le blanc entre paragraphes sur leurs lignes moyennes.
  lignes_paragraphe = max(1, ceiling(cible/caracteres_ligne))
  hauteur_ligne = interligne*em + espacement/lignes_paragraphe
  as.integer(max(0, floor(caracteres_ligne*floor(h/hauteur_ligne)*ncol*facteur)))
}

#' Constituer des paragraphes lorem dans un budget de caractères
#' @keywords internal
#' @noRd
.pub_demo_paragraphes = function(n, cible) {
  if (n < 10) return(character())
  texte = ""
  for (i in seq_len(5L)) {
    if (nchar(texte) >= n) break
    z = lorem::ipsum(paragraphs = max(1L, ceiling((n-nchar(texte))/300)))
    texte = trimws(gsub("[[:space:]]+", " ", paste(texte, paste(z, collapse = " "))))
  }
  mots = strsplit(texte, " ", fixed = TRUE)[[1L]]
  mots = mots[nzchar(mots)]
  if (!length(mots)) stop("lorem n'a pas produit de texte.", call. = FALSE)
  mots = mots[cumsum(nchar(mots)+1L)-1L <= n]
  res = character()
  while (length(mots)) {
    limite = sample(seq.int(max(20L, round(cible*0.7)), round(cible*1.3)), 1L)
    k = max(1L, sum(cumsum(nchar(mots)+1L)-1L <= limite))
    res = c(res, paste(mots[seq_len(k)], collapse = " "))
    mots = mots[-seq_len(k)]
  }
  res
}

#' Construire le HTML d'un bloc de texte fictif
#' @keywords internal
#' @noRd
.pub_demo_bloc = function(p, taille, interligne, espacement, puces = FALSE) {
  tags = htmltools::tags
  police = sprintf("font-size:%spt;line-height:%s;",
                    format(taille, decimal.mark = ".", trim = TRUE),
                    format(interligne, decimal.mark = ".", trim = TRUE))
  # Dans le flux, laisser le CSS et le moteur d'équilibrage gérer les marges.
  marge = if (is.null(espacement)) "" else
    sprintf("margin:0 0 %smm 0;", format(espacement, decimal.mark = ".", trim = TRUE))
  style = paste0(police, marge)
  contenu = if (puces) tags$ul(style = paste0(police, "margin:0;padding-left:4mm;"),
    lapply(p, function(x) tags$li(style = style, x))) else
      lapply(p, function(x) tags$p(style = style, x))
  tags$div(style = police, contenu)
}

#' Incorporer une image locale de démonstration
#' @keywords internal
#' @noRd
.pub_demo_image = function(f, alt) {
  mime = switch(tolower(tools::file_ext(f)), svg = "image/svg+xml",
                png = "image/png", jpg = "image/jpeg", jpeg = "image/jpeg",
                gif = "image/gif", webp = "image/webp", NULL)
  if (is.null(mime)) stop("Format d'image non pris en charge : ", f, call. = FALSE)
  htmltools::tags$img(src = base64enc::dataURI(file = f, mime = mime), alt = alt)
}

#' Générer un visuel SVG neutre ou un graphique de données fictives
#' @keywords internal
#' @noRd
.pub_demo_svg = function(dossier, nom, graphique = FALSE, ratio = 1.5) {
  f = tempfile("visuel-", tmpdir = dossier, fileext = ".svg")
  w = 600L; h = as.integer(max(120, min(800, round(w/ratio))))
  if (graphique) {
    v = sample(30:95, 5L)
    largeur = w-140
    pas = (h-35)/5
    barre = min(35, pas*0.65)
    corps = vapply(seq_along(v), function(i) {
      y = 8 + (i-1)*pas
      sprintf(paste0('<text x="8" y="%.2f" fill="#435563" font-size="12">Groupe %s</text>',
                     '<rect x="95" y="%.2f" width="%.2f" height="%.2f" fill="#277cb6"/>',
                     '<text x="%.2f" y="%.2f" font-size="12" fill="#435563">%d</text>'),
              y+barre*0.72, LETTERS[i], y, largeur*v[i]/100, barre,
              101+largeur*v[i]/100, y+barre*0.72, v[i])
    }, character(1))
    corps = c(corps, sprintf('<text x="8" y="%d" font-size="12" fill="#607485">Valeurs fictives</text>', h-8L))
  } else {
    libelle = if (nom == "logo2") "ILLUSTRATION" else if (nom == "pied_qr") "QR" else "LOGO"
    corps = sprintf(paste0('<rect x="0" y="0" width="%d" height="%d" fill="#e1eaf2"/>',
                           '<rect x="8" y="8" width="%d" height="%d" fill="none" stroke="#90a9bc" stroke-dasharray="6 4"/>',
                           '<text x="50%%" y="50%%" dominant-baseline="middle" text-anchor="middle" font-size="30" fill="#47657b">%s</text>'),
                     w,h,w-16,h-16,libelle)
  }
  writeLines(c(sprintf('<svg xmlns="http://www.w3.org/2000/svg" width="%d" height="%d" viewBox="0 0 %d %d">', w,h,w,h),
               sprintf('<rect width="%d" height="%d" fill="#f5f7f9"/>', w,h),
               corps, "</svg>"), f, useBytes = TRUE)
  f
}
