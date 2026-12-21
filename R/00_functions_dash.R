# 00_functions
# ------------------------------------------------------------------------------

# BUILD DASHBOARD

# biblio
#' @title Valeur de remplacement
#' @description Retourne b uniquement lorsque a est NULL.
#'
#' @param a Objet à examiner.
#' @param b Valeur de remplacement.
#' @return Objet a ou b.
#' @keywords internal
#' @noRd
`%||%` = function(a, b) if (is.null(a)) b else a

#' @title Nettoyer un texte LaTeX
#' @description Remplace certaines commandes et caractères LaTeX par du texte lisible.
#'
#' @param x Vecteur de caractères ou NULL.
#' @return Vecteur de caractères nettoyé ou NULL.
#' @keywords internal
#' @noRd
nettoyer_tex = function(x) {
  if (is.null(x)) return(NULL)
  x = gsub("\\\\%", "%", x)
  x = gsub("\\\\&", "&", x)
  x = gsub("\\\\_", "_", x)
  x = gsub("\\\\\\$", "$", x)
  x = gsub("\\\\#", "#", x)
  x = gsub("~", "\u00a0", x)
  x = gsub("--", "\u2013", x)
  x = gsub("\\\\(textit|emph|textbf)\\{([^}]*)\\}", "\\2", x)
  x = gsub("[{}]", "", x)
  x = gsub("\\s+", " ", x)
  trimws(x)
}

#' @title Lire un fichier BibTeX
#' @description Extrait les champs bibliographiques et nettoie les champs textuels.
#'
#' @param path Chemin du fichier BibTeX.
#' @return Liste de références bibliographiques.
#' @family bibliographie
#' @export
lire_bib = function(path) {
  refs = bibtex::read.bib(path, encoding = "UTF-8")
  lapply(seq_along(refs), function(i) {
    r = unclass(refs[i])[[1]]          # liste brute des champs de l'entrée i
    # g()    : champ nettoyé (texte affiché)
    # graw() : champ brut (pour url et doi)
    g = function(champ) { v = r[[champ]]; if (is.null(v)) NULL else nettoyer_tex(as.character(v)) }
    graw = function(champ) { v = r[[champ]]; if (is.null(v)) NULL else as.character(v) }
    list(
      cle         = names(refs)[i],
      author      = paste(format(refs[i]$author, include = c("given", "family")),
                          collapse = " and "),
      year        = g("year"),
      title       = g("title"),
      journal     = g("journal"),
      booktitle   = g("booktitle"),
      publisher   = g("publisher"),
      institution = g("institution"),
      volume      = g("volume"),
      pages       = g("pages"),
      abstract    = g("abstract"),
      url         = graw("url"),
      doi         = graw("doi")
    )
  })
}

# formater le champ auteurs
#' @title Formater les auteurs
#' @description Remplace les séparateurs BibTeX par des séparateurs français.
#'
#' @param a Chaîne contenant les auteurs séparés par and, ou NULL.
#' @return Chaîne de caractères.
#' @keywords internal
#' @noRd
formater_auteurs = function(a) {
  if (is.null(a) || a == "") return("")
  aut = trimws(strsplit(a, "\\s+and\\s+")[[1]])
  if (length(aut) > 2)
    paste0(paste(aut[-length(aut)], collapse = ", "), " et ", aut[length(aut)])
  else paste(aut, collapse = " et ")
}

#' @title Construire une référence HTML
#' @description Construit une entrée de bibliographie avec un lien éventuel vers la publication.
#'
#' @param r Liste des champs d'une référence issue de lire_bib().
#' @return Balise HTML li.
#' @keywords internal
#' @noRd
#' @importFrom htmltools tags
ref_html = function(r) {
  url = r$url
  if (is.null(url) && !is.null(r$doi))
    url = paste0("https://doi.org/", sub("^https?://(dx\\.)?doi\\.org/", "", r$doi))
  titre = if (!is.null(url))
    tags$a(href = url, target = "_blank", rel = "noopener noreferrer", r$title) else r$title
  support = r$journal %||% r$booktitle %||% r$publisher %||% r$howpublished
  details = paste(c(support,
                     if (!is.null(r$volume)) paste0("vol. ", r$volume),
                     if (!is.null(r$pages))  paste0("p. ", gsub("--", "–", r$pages))),
                   collapse = ", ")
  tags$li(id = r$cle,
          formater_auteurs(r$author), " (", r$year %||% "s.d.", "). ",
          titre, ". ", tags$em(details), ".")
}

#' @title Construire une bibliographie
#' @description Produit une liste ordonnée de références, éventuellement triées par auteur et année.
#'
#' @param path Chemin du fichier BibTeX.
#' @param trier Booléen indiquant si les références doivent être triées.
#' @return Balise HTML ol.
#' @family bibliographie
#' @export
#' @importFrom htmltools tags
bibliographie = function(path, trier = TRUE) {
  refs = lire_bib(path)
  if (trier) {
    ord = order(vapply(refs, function(r) tolower(r$author %||% ""), ""),
                 vapply(refs, function(r) r$year %||% "", ""))
    refs = refs[ord]
  }
  tags$ol(class = "biblio", lapply(refs, ref_html))
}

# Une référence = une dash_box (titre cliquable, auteurs, année, support, résumé)
#' @title Construire une carte bibliographique
#' @description Présente le titre, les auteurs, l'année, le support et le résumé.
#'
#' @param r Liste des champs d'une référence issue de lire_bib().
#' @return Balise HTML div.
#' @keywords internal
#' @noRd
#' @importFrom htmltools tags div h3 tagList em
ref_box = function(r) {
  url = (r$url %||% if (!is.null(r$doi))
            paste0("https://doi.org/", sub("^https?://(dx\\.)?doi\\.org/", "", r$doi)))
  titre = if (!is.null(url))
    tags$a(href = url, target = "_blank", rel = "noopener noreferrer", r$title) else r$title
  support = r$journal %||% r$booktitle %||% r$publisher %||% r$institution
  div(class = "box ref-box", id = r$cle, style = "flex-grow:1",
      h3(titre),
      div(class = "ref-meta",
          formater_auteurs(r$author), " (", r$year %||% "s.d.", ")",
          if (!is.null(support)) tagList(" · ", tags$em(support))),
      div(class = "ref-abstract",
          if (!is.null(r$abstract)) r$abstract else em("Pas de résumé.")))
}

# Grille de boîtes : n références, ncol colonnes
#' @title Afficher une grille bibliographique
#' @description Dispose les premières références dans une grille de cartes.
#'
#' @param path Chemin du fichier BibTeX.
#' @param n Nombre maximal de références.
#' @param ncol Nombre de colonnes par ligne.
#' @return Liste de balises HTML.
#' @family bibliographie
#' @export
#' @importFrom htmltools tagList
#' @importFrom utils head
biblio_grid = function(path, n = 4, ncol = 2) {
  refs   = head(lire_bib(path), n)
  boxes  = lapply(refs, ref_box)
  lignes = split(boxes, ceiling(seq_along(boxes) / ncol))
  tagList(lapply(lignes, function(l)
    do.call(dash_row, c(lapply(l, function(b) dash_col(b, w = 12 / ncol)), list(h = 1)))))
}

# --- Contenu -----------------------------------------------------------
# Texte / markdown -> HTML (commonmark ou markdown si disponibles, sinon <pre>)
#' @title Afficher un fichier texte ou Markdown
#' @description Convertit un fichier Markdown en HTML si un moteur est disponible, sinon affiche le texte brut.
#'
#' @param path Chemin du fichier texte ou Markdown.
#' @return Fragment HTML ou balise HTML.
#' @family contenu
#' @export
#' @importFrom htmltools p em HTML tags
md_file = function(path) {
  if (!file.exists(path)) return(p(em("Fichier introuvable : ", path)))
  txt = paste(readLines(path, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  if (grepl("\\.md$", path, ignore.case = TRUE)) {
    if (requireNamespace("commonmark", quietly = TRUE))
      return(HTML(commonmark::markdown_html(txt)))
    if (requireNamespace("markdown", quietly = TRUE))
      return(HTML(markdown::mark_html(text = txt, template = FALSE)))
  }
  tags$pre(txt)
}

#' @title Afficher un texte en colonnes
#' @description Dispose le contenu d'un fichier en colonnes CSS.
#'

#' @param path Chemin vers un fichier Markdown. Ignoré si `texte` est renseigné.
#' @param texte Chaîne de caractères contenant du Markdown à convertir
#'   directement en HTML, sans fichier intermédiaire. Par défaut, `NULL`.
#' @param n Nombre de colonnes.
#' @param gap Espacement CSS entre colonnes.
#' @param regle Booléen activant la classe de séparation.
#' @param font_size Taille CSS du texte.
#' @param line_height Hauteur relative des lignes.
#' @return Balise HTML div.
#' @family contenu
#' @export
#' @importFrom htmltools div
md_colonnes = function(path = NULL, n = 3, gap = "32px",
                       regle = TRUE, font_size = "14px",
                       line_height = 1.55, texte = NULL) {
  div(
    class = paste(c("md-colonnes", if (regle) "avec-regle"),
                  collapse = " "),
    style = paste0(
      "column-count:", n, ";",
      "column-gap:", gap, ";",
      "font-size:", font_size, ";",
      "line-height:", line_height, ";"
    ),
    if (is.null(texte))
      md_file(path)
    else
      htmltools::HTML(commonmark::markdown_html(texte))
  )
}




# --- Enveloppe cliquable -----------------------------------------------
# Enveloppe un élément dans un lien couvrant toute la carte
#' @title Rendre un élément cliquable
#' @description Enveloppe un élément dans un lien lorsque l'URL est renseignée.
#'
#' @param x Élément HTML.
#' @param url Adresse du lien ou NULL.
#' @param h Poids relatif de croissance CSS.
#' @param nouvel_onglet Booléen indiquant si le lien s'ouvre dans un nouvel onglet.
#' @return Élément initial ou balise HTML a.
#' @family contenu
#' @export
#' @importFrom htmltools tags
#' @examples
#' cliquable(htmltools::div("Voir"), "https://example.org")
cliquable = function(x, url = NULL, h = 1, nouvel_onglet = TRUE) {
  if (is.null(url) || is.na(url) || url == "") return(x)
  if (startsWith(url, "#")) nouvel_onglet = FALSE
  tags$a(href = url, class = "kpi-lien",
         style = paste0("flex-grow:", h),
         target = if (nouvel_onglet) "_blank",
         rel = if (nouvel_onglet) "noopener noreferrer",
         x)
}

# afficher une table flextable
#' @title Afficher un tableau flextable
#' @description Convertit un tableau flextable en contenu HTML.
#'
#' @param ft Objet flextable.
#' @return Objet HTML produit par flextable.
#' @family contenu
#' @export
#' @importFrom flextable htmltools_value
ft_html = function(ft) {
  ft$properties$opts_html$extra_class = unique(c(
    ft$properties$opts_html$extra_class,
    "no-shadow-dom"
  ))
  flextable::htmltools_value(ft)
}

# Ne ferme que le périphérique ouvert par la fonction, s'il existe encore.
#' Fermer un périphérique graphique ouvert par le package
#' @param id Numéro du périphérique.
#' @return NULL, invisiblement.
#' @keywords internal
#' @noRd
.fermer_peripherique = function(id) {
  if (id %in% grDevices::dev.list()) grDevices::dev.off(which = id)
  invisible(NULL)
}

# Graphique (base R ou ggplot) -> <img> en base64
#' @title Embarquer un graphique PNG
#' @description Évalue une expression graphique et encode le fichier PNG en base64.
#'
#' @param expr Expression produisant un graphique base R ou ggplot.
#' @param width Largeur en pixels.
#' @param height Hauteur en pixels.
#' @param res Résolution en points par pouce.
#' @return Balise HTML img.
#' @family graphiques
#' @export
#' @importFrom grDevices png
#' @importFrom htmltools tags
#' @examples
#' plot_html(plot(1:10))
plot_html = function(expr, width = 700, height = 400, res = 100) {
  f = tempfile(fileext = ".png")
  on.exit(unlink(f), add = TRUE)
  png(f, width = width, height = height, res = res)
  id = grDevices::dev.cur()
  on.exit(.fermer_peripherique(id), add = TRUE, after = FALSE)
  r = eval.parent(substitute(expr))
  if (inherits(r, "ggplot")) print(r)
  .fermer_peripherique(id)
  tags$img(src = base64enc::dataURI(file = f, mime = "image/png"),
           style = "max-width:100%;height:auto;")
}

# Graphique ggplot -> SVG en ligne, s'étire à 100 % de la largeur du conteneur
#' @title Embarquer un graphique SVG
#' @description Insère un graphique SVG directement dans un conteneur HTML.
#'
#' @param p Objet graphique imprimable, notamment ggplot.
#' @param width Largeur en pouces.
#' @param height Hauteur en pouces.
#' @return Balise HTML div.
#' @family graphiques
#' @export
#' @importFrom grDevices svg
#' @importFrom htmltools div HTML
plot_full = function(p, width = 10, height = 6) {
  f = tempfile(fileext = ".svg")
  on.exit(unlink(f), add = TRUE)
  svg(f, width = width, height = height)
  id = grDevices::dev.cur()
  on.exit(.fermer_peripherique(id), add = TRUE, after = FALSE)
  print(p)
  .fermer_peripherique(id)
  svg_txt = paste(readLines(f, warn = FALSE), collapse = "\n")
  svg_txt = sub("^\\s*<\\?xml[^>]*\\?>", "", svg_txt)
  div(class = "plot-full", HTML(trimws(svg_txt)))
}

#' @title Embarquer un graphique PNG pleine largeur
#' @description Imprime un graphique dans un fichier PNG puis l'embarque en base64.
#'
#' @param p Objet graphique imprimable.
#' @param width Largeur en pixels.
#' @param height Hauteur en pixels.
#' @param res Résolution en points par pouce.
#' @return Balise HTML div.
#' @family graphiques
#' @export
#' @importFrom grDevices png
#' @importFrom htmltools div tags
plot_full_png = function(p, width = 1600, height = 900, res = 150) {
  f = tempfile(fileext = ".png")
  on.exit(unlink(f), add = TRUE)
  png(f, width = width, height = height, res = res)
  id = grDevices::dev.cur()
  on.exit(.fermer_peripherique(id), add = TRUE, after = FALSE)
  print(p)
  .fermer_peripherique(id)
  div(class = "plot-full",
      tags$img(src = base64enc::dataURI(file = f, mime = "image/png")))
}

# Sorties consoles
#' @title Afficher une sortie console
#' @description Capture la sortie de print() dans un bloc préformaté.
#'
#' @param x Objet à afficher.
#' @return Balise HTML pre.
#' @family contenu
#' @export
#' @importFrom utils capture.output
#' @importFrom htmltools tags
#' @examples
#' sortie_print(summary(1:10))
sortie_print = function(x) {
  tags$pre(paste(capture.output(print(x)), collapse = "\n"))
}

# Un lien cliquable (s'ouvre dans un nouvel onglet)
#' @title Créer un lien hypertexte
#' @description Construit un lien ouvrant un nouvel onglet.
#'
#' @param url Adresse du lien.
#' @param texte Libellé du lien.
#' @return Balise HTML a.
#' @family contenu
#' @export
#' @importFrom htmltools tags
#' @examples
#' lien("https://example.org", "Exemple")
lien = function(url, texte = url)
  tags$a(href = url, texte, target = "_blank", rel = "noopener noreferrer")

# Liste de liens, les uns sous les autres
# urls : vecteur (ou liste) d'URL ; textes : libellés optionnels (même longueur)
#' @title Créer une liste de liens
#' @description Présente plusieurs liens dans une liste HTML.
#'
#' @param urls Vecteur ou liste d'URL.
#' @param textes Vecteur de libellés de même longueur, ou NULL.
#' @return Balise HTML ul.
#' @family contenu
#' @export
#' @importFrom htmltools tags
#' @examples
#' liens(c("https://example.org", "https://www.r-project.org"))
liens = function(urls, textes = NULL) {
  urls = unlist(urls, use.names = FALSE)
  if(is.null(textes)) textes = urls
  tags$ul(class = "liens",
          Map(function(u, t) tags$li(lien(u, t)), urls, textes) |> unname())
}

# Image locale embarquée en base64 (HTML autonome)
#' @title Embarquer une image locale
#' @description Encode une image en base64 pour éviter une dépendance au fichier source.
#'
#' @param path Chemin de l'image.
#' @param alt Texte alternatif.
#' @param width Largeur maximale CSS.
#' @param legende Légende facultative.
#' @return Balise HTML figure ou message si le fichier est absent.
#' @family images
#' @export
#' @importFrom htmltools p em tags
image_emb = function(path, alt = "", width = "100%", legende = NULL) {
  if (!file.exists(path)) return(p(em("Image introuvable : ", path)))
  ext  = tolower(tools::file_ext(path))
  mime = switch(ext,
    png = "image/png", jpg = , jpeg = "image/jpeg", gif = "image/gif",
    svg = "image/svg+xml", webp = "image/webp", "application/octet-stream")
  src = base64enc::dataURI(file = path, mime = mime)
  tags$figure(class = "figure",
    tags$img(src = src, alt = alt, style = paste0("max-width:", width, ";height:auto;")),
    if (!is.null(legende)) tags$figcaption(legende))
}

# Image distante (URL) : non embarquée, nécessite une connexion
#' @title Afficher une image distante
#' @description Insère une image référencée par une URL, sans l'embarquer.
#'
#' @param url Adresse de l'image.
#' @param alt Texte alternatif.
#' @param width Largeur maximale CSS.
#' @param legende Légende facultative.
#' @return Balise HTML figure.
#' @family images
#' @export
#' @importFrom htmltools tags
image_url = function(url, alt = "", width = "100%", legende = NULL)
  tags$figure(class = "figure",
    tags$img(src = url, alt = alt, style = paste0("max-width:", width, ";height:auto;")),
    if (!is.null(legende)) tags$figcaption(legende))

# Plusieurs images côte à côte ; elles se partagent la largeur de la box
#' @title Aligner plusieurs images
#' @description Embarque plusieurs images dans un conteneur flexible.
#'
#' @param paths Chemins des images.
#' @param height Hauteur CSS des images.
#' @param gap Espacement CSS.
#' @param align Alignement horizontal left, center ou right.
#' @param alts Textes alternatifs ou NULL.
#' @return Balise HTML div.
#' @family images
#' @export
#' @importFrom htmltools tags div
images_row = function(paths, height = "100px", gap = "2px",
                       align = c("left", "center", "right"), alts = NULL) {
  align = match.arg(align)
  just  = c(left = "flex-start", center = "center", right = "flex-end")[[align]]
  if (is.null(alts)) alts = basename(paths)
  imgs = Map(function(p, a) {
    ext = tolower(tools::file_ext(p))
    mime = switch(ext, png = "image/png", jpg = , jpeg = "image/jpeg",
                   gif = "image/gif", svg = "image/svg+xml",
                   webp = "image/webp", "application/octet-stream")
    tags$img(src = base64enc::dataURI(file = p, mime = mime), alt = a,
             style = paste0("display:block;margin:0;padding:0;height:", height,
                            ";width:auto;max-width:none;flex:0 0 auto;"))
  }, paths, alts)
  div(style = paste0("display:flex;flex-wrap:wrap;align-items:flex-start;",
                     "justify-content:", just, ";gap:", gap, ";"),
      unname(imgs))
}

# Icône issue d'un fichier image (logo, png, svg...)
#' @title Embarquer une icône
#' @description Encode une icône locale en base64.
#'
#' @param path Chemin de l'icône.
#' @param taille Taille CSS de l'icône.
#' @return Balise HTML img.
#' @family images
#' @export
#' @importFrom htmltools tags
icone_fichier = function(path, taille = "44px") {
  ext  = tolower(tools::file_ext(path))
  mime = switch(ext, svg = "image/svg+xml", jpg = , jpeg = "image/jpeg", "image/png")
  tags$img(src = base64enc::dataURI(file = path, mime = mime),
           style = paste0("width:", taille, ";height:", taille, ";object-fit:contain;"))
}

#' @title Insérer une icône SVG
#' @description Insère le SVG en ligne et peut adapter certaines couleurs à currentColor.
#'
#' @param path Chemin du fichier SVG.
#' @param taille Taille CSS de l'icône.
#' @param recolorer Booléen activant le remplacement de certaines couleurs.
#' @return Balise HTML div ou span si le fichier est absent.
#' @family images
#' @export
#' @importFrom htmltools span div HTML
icone_svg = function(path, taille = "44px", recolorer = TRUE) {
  if (!file.exists(path)) return(span("?"))
  x = paste(readLines(path, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  # retire l'en-tête XML, le DOCTYPE et les commentaires (invalides dans le HTML)
  x = sub("^\\s*<\\?xml[^>]*\\?>", "", x)
  x = gsub("<!DOCTYPE[^>]*>", "", x)
  x = gsub("<!--.*?-->", "", x)
  # fait suivre la couleur du texte (icone_color / text_color)
  if (recolorer) {
    x = gsub('(fill|stroke)="(#[0-9a-fA-F]{3,8}|black|white|rgb\\([^)]*\\))"',
              '\\1="currentColor"', x)
  }
  # taille imposée par le CSS : on retire width/height de la balise <svg> racine
  x = sub("(<svg[^>]*?)\\swidth=\"[^\"]*\"", "\\1", x)
  x = sub("(<svg[^>]*?)\\sheight=\"[^\"]*\"", "\\1", x)
  div(style = paste0("width:", taille, ";height:", taille, ";display:flex;"),
      HTML(trimws(x)))
}

# Répartit une liste de KPI en lignes de ncol éléments
#' @title Répartir des indicateurs en lignes
#' @description Répartit une liste de KPI en groupes de taille maximale ncol.
#'
#' @param kpis Liste d'indicateurs HTML.
#' @param ncol Nombre d'indicateurs par ligne.
#' @return Liste de lignes HTML.
#' @family positionnement
#' @export
kpi_lignes = function(kpis, ncol = 3) {
  groupes = split(kpis, ceiling(seq_along(kpis) / ncol))
  unname(lapply(groupes, function(g)
    do.call(dash_row, c(lapply(g, function(k) dash_col(k, w = 12 / ncol)),
                   list(h = 1)))))
}

#' @title Construire une disposition à deux colonnes
#' @description Organise des indicateurs et des blocs de contenu en deux colonnes.
#'
#' @param kpis_g Liste des indicateurs de gauche.
#' @param bloc_g Bloc de contenu gauche.
#' @param kpi_d Indicateur de droite.
#' @param bloc_d Bloc de contenu droit.
#' @param w Vecteur des deux largeurs sur douze unités.
#' @param ncol Nombre de KPI par ligne à gauche.
#' @param h_g Poids relatifs des deux blocs de gauche.
#' @param h_d Poids relatifs des deux blocs de droite.
#' @return Balise HTML div.
#' @family positionnement
#' @export
tab_2col = function(kpis_g, bloc_g, kpi_d, bloc_d,
                    w = c(8, 4),          # largeurs des 2 colonnes (sur 12)
                    ncol = 3,             # KPI par ligne, colonne de gauche
                    h_g = c(1, 3),        # hauteurs relatives, colonne de gauche
                    h_d = c(1, 5)) {      # hauteurs relatives, colonne de droite
  dash_row(h = 1,
    dash_col(w = w[1],
      dash_row(h = h_g[1], do.call(dash_col, c(kpi_lignes(kpis_g, ncol), list(w = 12)))),
      dash_row(h = h_g[2], dash_col(bloc_g, w = 12))),
    dash_col(w = w[2],
      dash_row(h = h_d[1], dash_col(kpi_d, w = 12)),
      dash_row(h = h_d[2], dash_col(bloc_d, w = 12))))
}

# KPI avec icône : label, valeur, détail optionnel
#' @title Créer un indicateur avec icône
#' @description Présente un indicateur, une icône et éventuellement un détail et un lien.
#'
#' @param label Libellé.
#' @param value Valeur affichée.
#' @param icone Élément HTML représentant l'icône.
#' @param color Couleur CSS principale.
#' @param detail Détail facultatif.
#' @param detail_color Couleur CSS du détail.
#' @param text_color Couleur CSS du texte.
#' @param icone_color Couleur CSS de l'icône.
#' @param h Poids relatif de croissance.
#' @param url Adresse facultative du lien.
#' @param fill Mode de coloration border ou full.
#' @return Balise HTML div ou a.
#' @family indicateurs
#' @export
#' @importFrom htmltools div
#' @examples
#' kpi_icone("Population", "1000", htmltools::span("+"))
kpi_icone = function(label, value, icone, color = "#28a745", detail = NULL,
                      detail_color = NULL, text_color = NULL, icone_color = NULL,
                      h = 1, url = NULL,
                      fill = c("border", "full")) {
  fill = match.arg(fill)
  style = if (fill == "border") {
    paste0("border-left:6px solid ", color)
  } else {
    paste0("background:", color, ";color:#fff")
  }
  # valeurs par défaut selon le mode
  if (is.null(text_color))   text_color   = if (fill == "full") "#fff" else NULL
  if (is.null(detail_color)) detail_color = if (fill == "full") "#fff" else color
  if (is.null(icone_color))  icone_color  = if (fill == "full") "#fff" else color
  # texte principal : posé en ligne sur le label et la valeur
  txt_style = if (!is.null(text_color)) paste0("color:", text_color)
  cliquable(
    div(class = paste(c("kpi kpi-icone", paste0("fill-", fill),
                        if (!is.null(url)) "cliquable"), collapse = " "),
        style = paste0(style, ";flex-grow:", h),
        div(class = "kpi-texte",
            div(class = "kpi-label", style = txt_style, label),
            div(class = "kpi-value", style = txt_style, value),
            if (!is.null(detail))
              div(class = "kpi-detail", style = paste0("color:", detail_color), detail)),
        div(class = "kpi-icone-img", style = paste0("color:", icone_color), icone)),
    url, h = h)
}


# --- Widgets -----------------------------------------------------------
#' @title Créer un indicateur simple
#' @description Présente un libellé et une valeur avec une bordure colorée.
#'
#' @param label Libellé.
#' @param value Valeur affichée.
#' @param color Couleur CSS de la bordure.
#' @param url Adresse facultative du lien.
#' @return Balise HTML div ou a.
#' @family indicateurs
#' @export
#' @importFrom htmltools div
#' @examples
#' kpi("Population", "1000")
kpi = function(label, value, color = "#2c7be5", url = NULL) {
  cliquable(
    div(class = "kpi", style = paste0("border-left:6px solid ", color),
        div(class = "kpi-label", label), div(class = "kpi-value", value)),
    url = url
  )
}

#' @title Créer une jauge
#' @description Affiche une barre dont la largeur correspond au pourcentage calculé.
#'
#' @param valeur Valeur numérique.
#' @param max Valeur numérique de référence non nulle.
#' @param color Couleur CSS de la barre.
#' @return Balise HTML div.
#' @family indicateurs
#' @export
#' @importFrom htmltools div
#' @examples
#' jauge(75)
jauge = function(valeur, max = 100, color = "#2c7be5") {
  pct = round(100 * valeur / max)
  div(class = "jauge",
      div(class = "jauge-bar",
          style = sprintf("width:%d%%;background:%s", pct, color), paste0(pct, " %")))
}

# --- Positionnement ----------------------------------------------------
# dash_box : titre, contenu défilant, hauteur relative (h), mode bord à bord (flush)
#' @title Créer une boîte de contenu
#' @description Construit une carte avec titre facultatif et paramètres de présentation.
#'
#' @param ... Éléments HTML à insérer.
#' @param title Titre facultatif.
#' @param h Poids relatif de hauteur.
#' @param flush Booléen activant le mode bord à bord.
#' @param class Classes CSS supplémentaires.
#' @param content_class Classes CSS du contenu.
#' @param pos Position center, left ou right.
#' @param url Adresse facultative du lien.
#' @return Balise HTML div ou a.
#' @family positionnement
#' @export
#' @importFrom htmltools div h3
#' @examples
#' dash_box("Contenu", title = "Titre")
dash_box = function(..., title = NULL, h = 1, flush = FALSE, class = NULL,
                content_class = NULL, pos = c("center", "left", "right"), 
                url = NULL) {
  pos = match.arg(pos)
  b = div(class = paste(c("box", if (flush) "flush", class), collapse = " "),
      style = paste0("flex-grow:", h),
      if (!is.null(title)) h3(title),
      div(class = paste(c("box-contenu", paste0("pos-", pos), content_class), collapse = " "), ...))
  cliquable(b, url = url, h = h)
}

# dash_col : n colonnes sur 12 ; les box empilées se partagent la hauteur selon leur h
#' @title Créer une colonne
#' @description Construit une colonne de la grille sur douze unités.
#'
#' @param ... Éléments HTML à insérer.
#' @param w Largeur en unités de grille.
#' @return Balise HTML div.
#' @family positionnement
#' @export
#' @importFrom htmltools div
#' @examples
#' dash_col(dash_box("Contenu"), w = 6)
dash_col = function(..., w = 12)
  div(class = "col", style = paste0("grid-column: span ", w), ...)

# dash_row : ligne de la grille ; h = poids relatif de la hauteur dans l'onglet
#' @title Créer une ligne
#' @description Construit une ligne de la grille avec un poids de hauteur relatif.
#'
#' @param ... Éléments HTML à insérer.
#' @param h Poids relatif de hauteur.
#' @return Balise HTML div.
#' @family positionnement
#' @export
#' @importFrom htmltools div
#' @examples
#' dash_row(dash_col(dash_box("Contenu")))
dash_row = function(..., h = 1)
  div(class = "row", style = paste0("flex-grow:", h), ...)

# --- Onglets -----------------------------------------------------------

#' @title Construire des onglets
#' @description Crée les boutons et panneaux associés aux onglets nommés.
#'
#' @param tabs Liste non vide de contenus HTML, avec des noms uniques.
#' @param scroll Vecteur des noms d'onglets défilants.
#' @return Liste de balises HTML.
#' @family positionnement
#' @export
#' @importFrom htmltools tags div tagList
#' @examples
#' make_tabs(list(Accueil = dash_box("Bienvenue")))
make_tabs = function(tabs, scroll = character()) {
  if (!is.list(tabs) || !length(tabs) || is.null(names(tabs)) ||
      anyNA(names(tabs)) || any(!nzchar(names(tabs))) ||
      anyDuplicated(names(tabs))) {
    stop("tabs doit être une liste non vide avec des noms uniques.", call. = FALSE)
  }
  ids = paste0("tab-", seq_along(tabs))
  btns = Map(function(id, nm, i)
    tags$button(class = paste("tab-btn", if (i == 1) "active"), `data-target` = id, nm),
    ids, names(tabs), seq_along(tabs))
  panels = Map(function(id, nm, content, i)
    div(id = id,
        class = paste(c("tab-panel", if (i == 1) "active",
                        if (nm %in% scroll) "scroll"), collapse = " "),
        content),
    ids, names(tabs), tabs, seq_along(tabs))
  tagList(div(class = "tab-bar", unname(btns)), unname(panels))
}

#' Résoudre un fichier de ressources du tableau de bord
#' @param nom Nom du fichier fourni dans inst/assets.
#' @param chemin Chemin personnalisé ou NULL.
#' @return Chemin du fichier.
#' @keywords internal
#' @noRd
.ressource_dash = function(nom, chemin = NULL) {
  if (is.null(chemin)) {
    env = environment(build_dashboard)
    chemin = if (isNamespace(env)) {
      system.file("assets", nom, package = getNamespaceName(env))
    } else {
      file.path("inst", "assets", nom)
    }
  }
  if (!is.character(chemin) || length(chemin) != 1L ||
      is.na(chemin) || !nzchar(chemin) ||
      !file.exists(chemin) || dir.exists(chemin)) {
    stop("Ressource introuvable : ", nom,
         ". Indiquer un chemin valide ou installer le package avec ses ressources.",
         call. = FALSE)
  }
  chemin
}

#' @title Construire un tableau de bord HTML
#' @description Assemble les onglets, le CSS et le JavaScript dans une page HTML enregistrée sur disque.
#'
#' @param tabs Liste non vide des contenus des onglets, avec des noms uniques.
#' @param file Chemin du fichier HTML de sortie.
#' @param css_file Chemin du fichier CSS personnalisé, ou NULL pour
#'   utiliser css1.css fourni par le package.
#' @param js_file Chemin du fichier JavaScript personnalisé, ou NULL pour
#'   utiliser tabs.js fourni par le package.
#' @param title Titre du tableau de bord.
#' @param scroll Vecteur des noms d'onglets avec défilement vertical.
#' @details Le CSS et le JavaScript sont intégrés directement dans le HTML.
#'   Les dépendances d'éventuels widgets HTML sont enregistrées dans le
#'   sous-répertoire lib, à côté du fichier HTML.
#'   Avec source(), les ressources par défaut sont recherchées dans
#'   inst/assets, relativement au répertoire courant.
#' @return Chemin du fichier créé, retourné invisiblement.
#' @family tableau de bord
#' @export
#' @importFrom htmltools tags HTML h1 save_html
#' @examples
#' dossier = tempfile()
#' dir.create(dossier)
#' fichier = build_dashboard(
#'   list(Accueil = dash_row(dash_col(dash_box(kpi("Population", 1000))))),
#'   file = file.path(dossier, "dashboard.html")
#' )
#' unlink(dossier, recursive = TRUE)
# build_dashboard = function(tabs,
#                            file = "output/dashboard.html",
#                            css_file = NULL,
#                            js_file = NULL,
#                            title = "Tableau de bord",
#                            scroll = character()) {
#     css_file = .ressource_dash("css1.css", css_file)
#     js_file = .ressource_dash("tabs.js", js_file)
#     lire = function(f) paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
#     page = tags$html(lang = "fr",
#     tags$head(tags$meta(charset = "utf-8"), tags$title(title),
#               tags$style(HTML(lire(css_file)))),
#     tags$body(tags$header(h1(title)), make_tabs(tabs, scroll = scroll),
#               tags$script(HTML(lire(js_file)))))
#     dir.create(dirname(file), showWarnings = FALSE, recursive = TRUE)
#     save_html(page, file, libdir = "lib")
#     invisible(file)
# }
build_dashboard = function(tabs,
                           file = "output/dashboard.html",
                           css_file = NULL,
                           js_file = NULL,
                           title = "Tableau de bord",
                           scroll = character()) {
  css_file = .ressource_dash("css1.css", css_file)
  js_file = .ressource_dash("tabs.js", js_file)
  lire = function(f) {
    paste(readLines(f, encoding = "UTF-8", warn = FALSE),
          collapse = "\n")
  }
  page = tags$html(
    lang = "fr",
    tags$head(
      tags$meta(charset = "utf-8"),
      tags$title(title),
      tags$style(HTML(lire(css_file)))
    ),
    tags$body(
      tags$header(
        h1(title),
        tags$button(
          id = "theme-toggle",
          type = "button",
          role = "switch",
          `aria-checked` = "false",
          tags$span("Mode sombre"),
          tags$span(
            class = "theme-switch",
            `aria-hidden` = "true"
          )
        )
      ),
      make_tabs(tabs, scroll = scroll),
      tags$script(HTML(lire(js_file)))
    )
  )
  dir.create(dirname(file), showWarnings = FALSE, recursive = TRUE)
  save_html(page, file, libdir = "lib")
  invisible(file)
}

#' Construire une ligne à colonnes de largeurs variables
#'
#' @description
#' Construit une ligne utilisant une grille CSS dynamique,
#' sans contrainte liée à une division en douze unités.
#'
#' @param blocs Liste des éléments HTML à afficher.
#' @param h Hauteur relative de la ligne.
#' @param w Vecteur des largeurs relatives des colonnes.
#'   Par défaut, toutes les colonnes ont la même largeur.
#' @return Une balise HTML de type div.
#' @keywords internal
#' @noRd
.onglet_ligne = function(blocs, h = 1, w = rep(1, length(blocs))) {
  stopifnot(
    length(blocs) > 0,
    is.numeric(w),
    length(w) == length(blocs),
    all(is.finite(w) & w > 0)
  )

  htmltools::div(
    class = "row",
    style = paste0(
      "flex-grow:", h, ";",
      "grid-template-columns:",
      paste0("minmax(0,", w, "fr)", collapse = " ")
    ),
    lapply(unname(blocs), function(x) dash_col(x, w = 1))
  )
}

#' Construire un onglet organisé par lignes
#'
#' @param ... Listes d'éléments HTML, une par ligne.
#' @param h Vecteur des hauteurs relatives des lignes.
#'   Par défaut, toutes les lignes ont la même hauteur.
#' @return Une liste de balises HTML.
#' @family positionnement
#' @export
onglet_lignes = function(..., h = NULL) {
  lignes = list(...)

  if (is.null(h)) h = rep(1, length(lignes))

  stopifnot(
    length(lignes) > 0,
    is.numeric(h),
    length(h) == length(lignes),
    all(is.finite(h) & h > 0),
    all(vapply(lignes, is.list, logical(1))),
    all(lengths(lignes) > 0)
  )

  htmltools::tagList(
    Map(function(l, poids) {
      .onglet_ligne(l, h = poids)
    }, lignes, h)
  )
}

#' Construire un onglet organisé par colonnes
#'
#' @param ... Listes d'éléments HTML, une par colonne.
#' @param w Vecteur des largeurs relatives des colonnes.
#'   Par défaut, toutes les colonnes ont la même largeur.
#' @return Une balise HTML.
#' @family positionnement
#' @export
onglet_colonnes = function(..., w = NULL) {
  colonnes = list(...)
  if (is.null(w)) w = rep(1, length(colonnes))
  stopifnot(
    length(colonnes) > 0,
    is.numeric(w),
    length(w) == length(colonnes),
    all(is.finite(w) & w > 0),
    all(vapply(colonnes, is.list, logical(1))),
    all(lengths(colonnes) > 0)
  )
  .onglet_ligne(lapply(colonnes, htmltools::tagList), w = w)
}
