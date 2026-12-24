#' Résoudre une ressource du mode publication
#' @param ... Composantes du chemin relatif à inst.
#' @return Chemin du fichier ou répertoire.
#' @keywords internal
#' @noRd
.pub_ressource = function(...) {
  env = environment(publication_template)
  chemin = if (isNamespace(env)) {
    system.file(..., package = getNamespaceName(env))
  } else file.path("inst", ...)
  if (!nzchar(chemin) || !file.exists(chemin))
    stop("Ressource publication introuvable : ", paste(..., collapse = "/"),
         call. = FALSE)
  chemin
}

#' Lister les modèles de publication disponibles
#' @return Vecteur de noms des modèles installés.
#' @family publication
#' @export
#' @examples
#' publication_modeles()
publication_modeles = function() {
  fichiers = list.files(.pub_ressource("templates", "publications"),
                        pattern = "\\.csv$", full.names = FALSE)
  tools::file_path_sans_ext(fichiers)
}

#' Vérifier la géométrie d'une maquette
#' @param m Data.frame décrivant les cases.
#' @param lignes Nombre de lignes de la grille verticale.
#' @return Le data.frame vérifié.
#' @keywords internal
#' @noRd
.pub_valider = function(m, lignes = 16L) {
  requis = c("page", "case", "x", "y", "w", "h", "type")
  if (!is.data.frame(m) || !nrow(m) || !all(requis %in% names(m)))
    stop("La maquette doit contenir : ", paste(requis, collapse = ", "),
         call. = FALSE)
  entier = function(x) is.numeric(x) && all(is.finite(x) & x == floor(x) & x > 0)
  if (length(lignes) != 1L || !entier(lignes))
    stop("lignes doit \u00eatre un entier positif.", call. = FALSE)
  if (!"ncol" %in% names(m)) m$ncol = 1L
  for (n in c("page", "x", "y", "w", "h", "ncol"))
    if (!entier(m[[n]])) stop(n, " doit contenir des entiers positifs.", call. = FALSE)
  m$case = as.character(m$case)
  m$type = as.character(m$type)
  if (anyNA(m$case) || any(!nzchar(m$case)) || anyDuplicated(m$case))
    stop("Les noms de cases doivent \u00eatre non vides et uniques.", call. = FALSE)
  types = c("titre", "chapo", "intertitre", "texte", 
            "figure", "tableau", "encadre",
            names(.pub_types_encadres()))
  if (anyNA(m$type) || any(!m$type %in% types))
    stop("Type de case inconnu. Types : ", paste(types, collapse = ", "), call. = FALSE)
  if (any(m$ncol > 3L) || any(m$x + m$w - 1L > 12L) ||
      any(m$y + m$h - 1L > lignes))
    stop("Case hors de la grille ou ncol sup\u00e9rieur \u00e0 3.", call. = FALSE)
  for (p in unique(m$page)) {
    grille = matrix("", nrow = lignes, ncol = 12L)
    for (i in which(m$page == p)) {
      rr = seq.int(m$y[i], m$y[i] + m$h[i] - 1L)
      cc = seq.int(m$x[i], m$x[i] + m$w[i] - 1L)
      collisions = unique(as.vector(grille[rr, cc, drop = FALSE]))
      collisions = collisions[nzchar(collisions)]
      if (length(collisions))
        stop("Page ", p, " : la case ", m$case[i], " chevauche ",
             paste(collisions, collapse = ", "), ".", call. = FALSE)
      grille[rr, cc] = m$case[i]
    }
  }
  m = m[order(m$page, m$y, m$x), c(requis, "ncol")]
  rownames(m) = NULL
  m
}

#' Charger une maquette de publication
#'
#' @description Une maquette est un tableau de cases nommées. Les coordonnées
#'   x et y partent de 1 ; w et h expriment des nombres de cellules.
#'   La largeur est fixée à 12 unités. Chaque page est indépendante.
#' @param template Nom d'un modèle installé, chemin d'un CSV UTF-8 séparé
#'   par des points-virgules, ou data.frame décrivant les cases.
#' @param lignes Nombre de lignes de la grille verticale (16 par défaut).
#' @return Un data.frame vérifié, prêt à être modifié ou utilisé.
#' @family publication
#' @export
#' @examples
#' m = publication_template("analyses")
#' m[, c("page", "case", "x", "y", "w", "h")]
publication_template = function(template = "analyses", lignes = 16L) {
  if (is.data.frame(template)) return(.pub_valider(template, lignes))
  if (!is.character(template) || length(template) != 1L || is.na(template))
    stop("template doit \u00eatre un nom, un chemin CSV ou un data.frame.", call. = FALSE)
  f = if (file.exists(template) && !dir.exists(template)) template else {
    choix = publication_modeles()
    if (!template %in% choix)
      stop("Mod\u00e8le inconnu : ", template, ". Choix : ",
           paste(choix, collapse = ", "), call. = FALSE)
    .pub_ressource("templates", "publications", paste0(template, ".csv"))
  }
  m = utils::read.csv(f, sep = ";", fileEncoding = "UTF-8",
                      stringsAsFactors = FALSE, check.names = FALSE)
  .pub_valider(m, lignes)
}

#' Enregistrer une maquette personnalisée
#' @param template Nom, chemin CSV ou data.frame d'une maquette.
#' @param file Chemin de sortie du fichier CSV.
#' @param lignes Nombre de lignes de la grille verticale.
#' @return Chemin enregistré, invisiblement.
#' @family publication
#' @export
#' @examples
#' f = tempfile(fileext = ".csv")
#' publication_sauver_template("analyses", f)
#' unlink(f)
publication_sauver_template = function(template, file, lignes = 16L) {
  m = publication_template(template, lignes)
  dir.create(dirname(file), showWarnings = FALSE, recursive = TRUE)
  utils::write.table(m, file, sep = ";", row.names = FALSE,
                     fileEncoding = "UTF-8", quote = TRUE, na = "")
  invisible(file)
}

#' Préparer le texte d'une publication
#'
#' @param texte Vecteur de chaînes de caractères.
#' @param fichier Chemin d'un fichier texte ou Markdown.
#' @param markdown Convertir le Markdown en HTML.
#' @param taille Taille de la police en points.
#'   NULL conserve la taille définie dans le CSS.
#' @return Fragment HTML.
#' @family publication
#' @export
publication_texte = function(texte = NULL, fichier = NULL,
                             markdown = TRUE, taille = NULL) {
  if (!is.null(fichier)) {
    if (!is.null(texte))
      stop("Fournir texte ou fichier, pas les deux.")
    if (!file.exists(fichier))
      stop("Fichier introuvable : ", fichier)
    texte = readLines(fichier, encoding = "UTF-8", warn = FALSE)
  }
  if (!markdown) {
    contenu = htmltools::tagList(
      lapply(unname(texte), htmltools::tags$p)
    )
  } else {
    txt = paste(texte, collapse = "\n")
    if (requireNamespace("commonmark", quietly = TRUE)) {
      contenu = htmltools::HTML(commonmark::markdown_html(txt))
    } else if (requireNamespace("markdown", quietly = TRUE)) {
      contenu = htmltools::HTML(
        markdown::mark_html(text = txt, template = FALSE)
      )
    } else {
      stop("Installer commonmark ou markdown.")
    }
  }
  if (is.null(taille))
    return(contenu)
  htmltools::div(
    style = paste0("font-size:", taille, "pt;"),
    contenu
  )
}

#' Exporter un graphique ggplot vers un fichier temporaire
#' @param graphique Objet ggplot.
#' @param largeur Largeur en pouces.
#' @param hauteur Hauteur en pouces.
#' @param res Résolution PNG.
#' @param format Format png ou svg.
#' @return URI base64 de l'image.
#' @keywords internal
#' @noRd
.pub_ggplot = function(graphique, largeur, hauteur, res, format) {
  if (!all(vapply(list(largeur, hauteur, res), function(x)
      is.numeric(x) && length(x) == 1L && is.finite(x) && x > 0, logical(1))))
    stop("largeur, hauteur et res doivent \u00eatre positifs.", call. = FALSE)
  f = tempfile(fileext = paste0(".", format))
  on.exit(unlink(f), add = TRUE)
  if (format == "svg") {
    grDevices::svg(f, width = largeur, height = hauteur)
  } else {
    grDevices::png(f, width = largeur, height = hauteur, units = "in", res = res,
                   bg = "white")
  }
  id = grDevices::dev.cur()
  on.exit(if (id %in% grDevices::dev.list()) grDevices::dev.off(id),
          add = TRUE, after = FALSE)
  print(graphique)
  grDevices::dev.off(id)
  base64enc::dataURI(file = f, mime = if (format == "svg") "image/svg+xml" else "image/png")
}

#' Construire une figure éditoriale
#'
#' @param image Chemin d'une image locale PNG, SVG, JPEG, GIF, WebP,
#'   ou objet ggplot à exporter.
#' @param titre Titre de la figure, facultatif.
#' @param source Source de la figure, facultative.
#' @param note Note ou indication de lecture, facultative.
#' @param numero Numéro de figure facultatif. NULL laisse le moteur
#'   attribuer un numéro au rendu.
#' @param alt Texte alternatif de l'image.
#' @param fit Ajustement de l'image : contain, cover, fill ou scale-down.
#' @param position Position CSS (object-position).
#' @param largeur,hauteur Dimensions en pouces pour un objet ggplot.
#' @param res Résolution en points par pouce du PNG produit depuis ggplot.
#' @param format Format d'export ggplot (png ou svg).
#' @return Objet de classe publication_figure, à injecter dans une case.
#' @family publication
#' @export
publication_figure = function(image, titre = NULL, source = NULL, note = NULL,
                               numero = NULL, alt = "",
                               fit = c("contain", "cover", "fill", "scale-down"),
                               position = "center", largeur = 7, hauteur = 4,
                               res = 180, format = c("png", "svg")) {
  fit = match.arg(fit)
  format = match.arg(format)
  if (inherits(image, "ggplot")) {
    src = .pub_ggplot(image, largeur, hauteur, res, format)
  } else {
    if (!is.character(image) || length(image) != 1L || is.na(image) ||
        !file.exists(image) || dir.exists(image))
      stop("image doit \u00eatre un fichier image existant ou un ggplot.", call. = FALSE)
    mime = switch(tolower(tools::file_ext(image)),
                   png = "image/png", svg = "image/svg+xml",
                   jpg = "image/jpeg", jpeg = "image/jpeg",
                   gif = "image/gif", webp = "image/webp", NULL)
    if (is.null(mime)) stop("Format d'image non pris en charge.", call. = FALSE)
    src = base64enc::dataURI(file = image, mime = mime)
  }
  structure(list(src = src, titre = titre, source = source, note = note,
                 numero = numero, alt = alt, fit = fit, position = position),
            class = "publication_figure")
}

#' Convertir une figure en balise HTML
#' @param f Objet publication_figure.
#' @param numero Numéro attribué par le moteur.
#' @return Balise HTML figure.
#' @keywords internal
#' @noRd
.pub_figure_html = function(f, numero) {
  num = if (is.null(f$numero)) numero else f$numero
  htmltools::tags$figure(
    class = "pub-figure",
    htmltools::tags$figcaption(
      if (!is.null(num)) htmltools::span(class = "pub-numero", num),
      if (!is.null(f$titre)) htmltools::tags$strong(f$titre)
    ),
    htmltools::div(class = "pub-visual",
      htmltools::tags$img(src = f$src, alt = f$alt,
                         style = paste0("object-fit:", f$fit, ";object-position:", f$position))),
    if (!is.null(f$note) || !is.null(f$source))
      htmltools::div(class = "pub-source",
        if (!is.null(f$note)) htmltools::div(f$note),
        if (!is.null(f$source)) htmltools::div(htmltools::tags$b("Source : "), f$source))
  )
}

#' Préparer le contenu d'une case de publication
#' @param x Contenu R ou HTML.
#' @param type Type de case.
#' @param numero Numéro automatique de figure.
#' @return Contenu HTML.
#' @keywords internal
#' @noRd
.pub_contenu = function(x, type, numero = NULL) {
  if (is.null(x))
    return(NULL)
  # Nouveaux encadrés éditoriaux
  if (type %in% names(.pub_types_encadres()))
    return(.pub_encadre_html(x, type))
  # Figures
  if (inherits(x, "publication_figure"))
    return(.pub_figure_html(x, numero))
  if (type == "figure" &&
      (inherits(x, "ggplot") ||
       (is.character(x) && length(x) == 1L &&
        !inherits(x, "html"))))
    return(.pub_figure_html(publication_figure(x), numero))
  # Contenus HTML
  if (inherits(x, c("shiny.tag", "shiny.tag.list",
                    "html", "htmlwidget")))
    return(x)
  # Flextable
  if (inherits(x, "flextable"))
    return(flextable::htmltools_value(x))
  # Textes
  if (is.character(x)) {
    if (type == "titre")
      return(htmltools::tags$h1(paste(x, collapse = " ")))
    if (type == "intertitre")
      return(htmltools::tags$h2(paste(x, collapse = " ")))
    return(publication_texte(x, markdown = FALSE))
  }
  stop("Contenu incompatible avec la case de type ",
       type, ".", call. = FALSE)
}

#' Générer une publication HTML paginée à partir d'une maquette
#'
#' @description Injecte des contenus dans une liste de cases nommées.
#'   Une maquette peut être réutilisée avec plusieurs contenus. Les images
#'   sont embarquées et les pages sont imprimables au format A4.
#' @param template Nom d'un modèle installé, chemin CSV ou data.frame.
#' @param contenus Liste nommée. Les noms correspondent à la colonne case.
#'   Les textes simples sont échappés ; utiliser publication_texte pour
#'   le Markdown, publication_figure pour les figures et leurs sources.
#'   Une figure accepte directement un chemin d'image ou un ggplot.
#'   NULL dans une case signifie volontairement vide. En mode flux, la case
#'   spéciale texte contient tout le corps de la publication et les réservations
#'   absentes ou NULL laissent place au texte.
#' @param file Chemin du fichier HTML. Si NULL, retourne une iframe
#'   dont le document HTML est intégré via srcdoc, pour un dashboard.
#'   Ce mode suppose des ressources embarquées ; les dépendances HTML
#'   externes nécessitent un fichier HTML classique.
#' @param titre Titre de l'onglet du navigateur et du bandeau courant.
#'   NULL reprend le texte de la case titre lorsque disponible.
#' @param collection Libellé de collection.
#' @param numero Numéro facultatif de publication.
#' @param date Date facultative de publication.
#' @param rubrique Libellé thématique facultatif dans le bandeau.
#' @param brouillon Afficher les cases non remplies, et la grille initialement.
#'   Les cases non remplies sont masquées à l'impression.
#' @param lignes Nombre de lignes de la grille verticale.
#' @param theme Nom de la charte graphique, indépendamment de la maquette.
#'   NULL utilise celle du modèle installé ou analyses pour une maquette personnalisée.
#' @param css_file Chemin du CSS personnalisé, ou NULL pour le style fourni.
#' @param js_file Chemin du JS personnalisé, ou NULL pour le script fourni.
#' @param flux Activer le texte continu. NULL détecte le modèle flux ou
#'   une entrée texte qui ne correspond pas à une case du CSV.
#' @param ncol Nombre de colonnes du flux (1, 2 ou 3). Les réservations
#'   doivent être alignées sur les limites de ces colonnes (adaptation
#'   automatique pour le modèle flux fourni).
#' @param pages_min Nombre minimal de pages en mode flux. Le moteur
#'   ajoute automatiquement des pages si nécessaire.
#' @return Chemin du document HTML, invisiblement, si file est renseigné.
#'   Si file est NULL, une balise HTML iframe intégrable dans une box.
#' @family publication
#' @export
#' @examples
#' f = tempfile(fileext = ".html")
#' publication_html("analyses", list(titre = "Une étude",
#'                  chapo = "Présentation de l’étude."), file = f)
#' unlink(f)
#' publication_html("flux", list(titre = "Une étude", texte = "Le texte."),
#'                  file = NULL, brouillon = FALSE)
publication_html = function(template = "analyses", contenus = list(),
                             file = file.path(tempdir(), "publication.html"),
                             titre = NULL,
                             collection = "Cahiers statistiques", numero = NULL,
                             date = NULL, rubrique = NULL, brouillon = TRUE,
                             lignes = 16L, theme = NULL, css_file = NULL, js_file = NULL,
                             flux = NULL, ncol = 3L, pages_min = 4L) {
  m = publication_template(template, lignes)
  if (!is.list(contenus) || (length(contenus) &&
       (is.null(names(contenus)) || anyNA(names(contenus)) ||
        any(!nzchar(names(contenus))) || anyDuplicated(names(contenus)))))
    stop("contenus doit \u00eatre une liste \u00e0 noms uniques.", call. = FALSE)
  if (is.null(titre)) {
    t = contenus[["titre"]]
    titre = if (is.character(t) && !inherits(t, "html")) paste(t, collapse = " ") else
      "Publication statistique"
  }
  if (is.null(flux)) flux = (is.character(template) && length(template) == 1L &&
    template == "flux") || ("texte" %in% names(contenus) && !"texte" %in% m$case)
  stopifnot(is.logical(flux), length(flux) == 1L, !is.na(flux))
  np = max(m$page)
  corps = NULL
  if (flux) {
    if (!is.numeric(ncol) || length(ncol) != 1L || !ncol %in% 1:3)
      stop("ncol doit \u00eatre 1, 2 ou 3.", call. = FALSE)
    if (!is.numeric(pages_min) || length(pages_min) != 1L ||
        !is.finite(pages_min) || pages_min < 1L || pages_min != floor(pages_min))
      stop("pages_min doit \u00eatre un entier positif.", call. = FALSE)
    if ("texte" %in% m$case || any(m$type == "texte"))
      stop("Le CSV du flux ne doit contenir que les r\u00e9servations, pas de cases texte.", call. = FALSE)
    np = max(np, pages_min)
    if (!is.null(contenus[["texte"]]))
      corps = .pub_contenu(contenus[["texte"]], "texte")
    # Une maquette vide en brouillon affiche les réservations proposées.
    # Dès qu'un texte est fourni, les réservations non alimentées sont libérées.
    if ("texte" %in% names(contenus) || length(contenus) || !brouillon) {
      actives = m$case %in% names(contenus)
      actives[actives] = !vapply(contenus[m$case[actives]], is.null, logical(1))
    } else actives = rep(TRUE, nrow(m))
    inconnu = setdiff(names(contenus), c(m$case, "texte"))
    if (length(inconnu)) stop("Case inconnue : ", paste(inconnu, collapse = ", "), call. = FALSE)
    m = m[actives, , drop = FALSE]
    unite = 12L / ncol
    # Adapter les réservations du modèle fourni aux colonnes choisies.
    # Les CSV personnalisés gardent leurs coordonnées exactes.
    if (is.character(template) && identical(template, "flux") && ncol != 3L && nrow(m)) {
      droite = ceiling((m$x - 1L + m$w) / unite) * unite
      m$x = floor((m$x - 1L) / unite) * unite + 1L
      m$w = droite - m$x + 1L
      m = .pub_valider(m, lignes)
    }
    .pub_alignement_flux(m, ncol, lignes)
    contenus = contenus[setdiff(names(contenus), "texte")]
  }
  inconnu = setdiff(names(contenus), m$case)
  if (flux) inconnu = character()
  if (length(inconnu)) stop("Case inconnue : ", paste(inconnu, collapse = ", "), call. = FALSE)
  manquantes = setdiff(m$case, names(contenus))
  if (!flux && !brouillon && length(manquantes))
    warning("Cases non remplies : ", paste(manquantes, collapse = ", "), call. = FALSE)
  if (is.null(css_file)) css_file = .pub_ressource("assets", "publication.css")
  if (is.null(js_file)) js_file = .pub_ressource("assets", "publication.js")
  lire = function(f) paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  tags = htmltools::tags
  chartes = c("analyses", "deux_colonnes", "graphiques", "modulaire")
  if (is.null(theme)) theme = if (is.character(template) &&
                                length(template) == 1L && template %in% chartes)
    template else "analyses"
  style_modele = match.arg(theme, chartes)
  meta = paste(c(if (!is.null(numero)) paste0("N\u00b0 ", numero), date), collapse = " \u00b7 ")
  # Numérotation selon l'ordre de lecture des cases de type figure,
  # en ignorant les cases vides.
  figures = m$case[m$type == "figure" & m$case %in% names(contenus)]
  figures = figures[!vapply(contenus[figures], is.null, logical(1))]
  pages = lapply(seq_len(np), function(p) {
    cellules = lapply(which(m$page == p), function(i) {
      r = m[i, ]
      rempli = r$case %in% names(contenus)
      fnum = if (r$case %in% figures) match(r$case, figures) else NULL
      contenu = if (rempli) {
        tryCatch(.pub_contenu(contenus[[r$case]], r$type, fnum),
                 error = function(e) stop("Case ", r$case, " : ",
                                            conditionMessage(e), call. = FALSE))
      } else if (brouillon) {
        htmltools::div(class = "pub-placeholder", r$case)
      }
      style = sprintf("--x:%d;--y:%d;--w:%d;--h:%d;--ncol:%d;",
                      r$x, r$y, r$w, r$h, r$ncol)
      tags$section(class = paste("pub-bloc", paste0("pub-", r$type)),
                    `data-case` = r$case, `data-x` = r$x, `data-y` = r$y,
                    `data-w` = r$w, `data-h` = r$h,
                    style = style,
                    htmltools::div(class = "pub-contenu", contenu))
    })
    tags$article(class = "pub-page", id = paste0("page-", p),
      tags$header(class = "pub-header",
        htmltools::div(class = "pub-brand", if (p == 1L) collection else titre),
        htmltools::div(class = "pub-meta", if (p == 1L) rubrique, meta)),
      htmltools::div(class = "pub-grid", style = paste0("--lignes:", lignes),
                     cellules, htmltools::div(class = "pub-grille", `aria-hidden` = "true")),
      tags$footer(class = "pub-footer", htmltools::span(collection),
                   htmltools::span(paste(p, "/", np))))
  })
  document = tags$html(lang = "fr",
    tags$head(tags$meta(charset = "UTF-8"),
              tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
              tags$title(titre), tags$style(htmltools::HTML(lire(css_file)))),
    tags$body(class = paste(if (brouillon) "pub-brouillon" else "pub-final",
                            paste0("pub-modele-", style_modele),
                            if (flux) "pub-mode-flux"),
      htmltools::div(class = "pub-toolbar",
        htmltools::span("flexidashR \u00b7 Publication"),
        tags$nav(`aria-label` = "Pages", lapply(seq_len(np), function(p)
          tags$a(href = paste0("#page-", p), p))),
        htmltools::div(class = "pub-actions",
          htmltools::span(id = "pub-diagnostic", role = "status"),
          tags$button(id = "pub-toggle", type = "button", `aria-pressed` =
                        if (brouillon) "true" else "false", "Grille de composition"),
          tags$button(id = "pub-print", type = "button", "Imprimer / PDF"))),
      tags$main(class = "pub-document", `data-flux` = if (flux) "true",
                `data-ncol` = if (flux) ncol, `data-lignes` = if (flux) lignes,
                pages),
      if (flux) tags$template(id = "pub-flux-source", corps),
      if (flux) tags$noscript(tags$p("Activer JavaScript pour la pagination automatique."), corps),
      tags$script(htmltools::HTML(lire(js_file))),
      if (flux) tags$script(htmltools::HTML(lire(.pub_ressource("assets", "publication_flux.js"))))))
  # Mode intégré : la publication conserve son propre contexte HTML.
  if (is.null(file)) {
    dossier = tempfile("flexidashR-publication-")
    dir.create(dossier)
    on.exit(unlink(dossier, recursive = TRUE), add = TRUE)
    tmp = file.path(dossier, "publication.html")
    htmltools::save_html(document, tmp, libdir = "lib")
    # Ne pas supprimer des dépendances nécessaires au rendu de l'iframe.
    if (length(list.files(file.path(dossier, "lib"), recursive = TRUE,
                          all.files = TRUE))) {
      stop("La publication contient des d\u00e9pendances HTML externes. ",
           "Utiliser un chemin dans file et une iframe avec src.",
           call. = FALSE)
    }
    return(tags$iframe(
      srcdoc = lire(tmp),
      title = titre,
      style = "display:block;width:100%;height:100%;border:0;"
    ))
  }
  # Mode classique : génération d'un fichier HTML autonome ou accompagné
  # de ses dépendances.
  dir.create(dirname(file), showWarnings = FALSE, recursive = TRUE)
  htmltools::save_html(document, file, libdir = "lib")
  invisible(file)
}

#' Intégrer un logo dans une publication HTML
#'
#' @param f Chemin du fichier image.
#' @param alt Texte alternatif du logo.
#' @param titre Titre facultatif au-dessus du logo.
#' @return Balise HTML contenant le logo.
#' @family publication
#' @export
logo_pub = function(f, alt = "", titre = NULL) {
  if (!file.exists(f) || dir.exists(f))
    stop("Fichier introuvable : ", f, call. = FALSE)
  mime = switch(
    tolower(tools::file_ext(f)),
    png  = "image/png",
    svg  = "image/svg+xml",
    jpg  = "image/jpeg",
    jpeg = "image/jpeg",
    webp = "image/webp",
    gif  = "image/gif",
    stop("Format non pris en charge : ", f, call. = FALSE)
  )
  htmltools::div(
    style = paste0(
      "display:flex; flex-direction:column;",
      "height:100%; width:100%; gap:5px;"
    ),
    if (!is.null(titre))
      htmltools::div(
        style = "font-weight:bold; font-size:9pt;",
        titre
      ),
    htmltools::div(
      style = "flex:1; min-height:0;",
      htmltools::tags$img(
        src = base64enc::dataURI(file = f, mime = mime),
        alt = alt,
        style = "width:100%; height:100%; object-fit:contain;"
      )
    )
  )
}
