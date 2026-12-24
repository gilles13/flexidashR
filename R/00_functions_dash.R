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
    r = unclass(refs[i])[[1]]          # liste brute des champs de l'entr\u00e9e i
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
                     if (!is.null(r$pages))  paste0("p. ", gsub("--", "\u2013", r$pages))),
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
          if (!is.null(support)) tagList(" \u00b7 ", tags$em(support))),
      div(class = "ref-abstract",
          if (!is.null(r$abstract)) r$abstract else em("Pas de r\u00e9sum\u00e9.")))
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

#' Afficher une sortie console
#'
#' @param x Objet R à afficher.
#' @param font_size Taille CSS de la police.
#' @return Une balise HTML de type pre.
#' @family contenu
#' @export
#' @importFrom htmltools tags
#' @importFrom utils capture.output
sortie_print = function(x, font_size = "13px") {
  tags$pre(
    style = paste0("font-size:", font_size, ";"),
    paste(capture.output(print(x)), collapse = "\n")
  )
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

#' Embarquer une image locale
#'
#' @param path Chemin de l'image.
#' @param alt Texte alternatif.
#' @param width Largeur maximale CSS en mode normal.
#' @param legende Légende facultative.
#' @param url Adresse facultative du lien.
#' @param fit Mode d'ajustement de l'image :
#'   normal, fill, contain, cover ou scale-down.
#' @param position Position CSS de l'image dans son conteneur,
#'   notamment lors du recadrage.
#' @return Une balise HTML figure ou a.
#' @family images
#' @export
#' @importFrom htmltools p em tags
image_emb = function(path, alt = "", width = "100%",
                     legende = NULL, url = NULL,
                     fit = c("normal", "fill", "contain",
                             "cover", "scale-down"),
                     position = "center") {

  fit = match.arg(fit)
  if (!file.exists(path))
    return(p(em("Image introuvable : ", path)))
  ext = tolower(tools::file_ext(path))
  mime = switch(ext,
    png = "image/png",
    jpg = , jpeg = "image/jpeg",
    gif = "image/gif",
    svg = "image/svg+xml",
    webp = "image/webp",
    "application/octet-stream"
  )
  src = base64enc::dataURI(file = path, mime = mime)
  style = if (fit == "normal") {
    paste0("max-width:", width, ";height:auto;")
  } else {
    paste0("object-fit:", fit, ";object-position:", position, ";")
  }
  cliquable(
    tags$figure(
      class = if (fit == "normal") "figure" else "figure figure-ajustee",
      tags$img(src = src, alt = alt, style = style),
      if (!is.null(legende)) tags$figcaption(legende)
    ),
    url = url
  )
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
    stop("tabs doit \u00eatre une liste non vide avec des noms uniques.", call. = FALSE)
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


# Helpers internes ------------------------------------------------------------

#' Construire un élément SVG
#' @param nom Nom de la balise SVG.
#' @param ... Attributs et contenus de la balise.
#' @return Une balise HTML.
#' @keywords internal
#' @noRd
.kpiv_tag = function(nom, ...) htmltools::tag(nom, list(...))

#' Construire un dessin SVG pour un KPI
#' @param ... Éléments SVG.
#' @param vue Dimensions logiques du dessin (viewBox).
#' @return Une balise SVG, décorative pour les lecteurs d'écran.
#' @keywords internal
#' @noRd
.kpiv_svg = function(..., vue = "0 0 200 100") {
  .kpiv_tag("svg", xmlns = "http://www.w3.org/2000/svg",
            viewBox = vue, preserveAspectRatio = "xMidYMid meet",
            `aria-hidden` = "true", focusable = "false", ...)
}

#' Vérifier un nombre scalaire fini
#' @param x Valeur à vérifier.
#' @param nom Nom de l'argument.
#' @return La valeur vérifiée, invisiblement.
#' @keywords internal
#' @noRd
.kpiv_nombre = function(x, nom) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x))
    stop(nom, " doit \u00eatre un nombre fini.", call. = FALSE)
  invisible(x)
}

#' Calculer la position d'une valeur dans un intervalle
#' @param value Valeur numérique.
#' @param min Borne inférieure.
#' @param max Borne supérieure.
#' @return Nombre compris entre zéro et un.
#' @keywords internal
#' @noRd
.kpiv_ratio = function(value, min, max) {
  .kpiv_nombre(value, "value")
  .kpiv_nombre(min, "min")
  .kpiv_nombre(max, "max")
  if (max <= min || value < min || value > max)
    stop("Il faut min < max et min <= value <= max.", call. = FALSE)
  (value - min) / (max - min)
}

#' Formater une valeur de KPI
#' @param x Valeur numérique.
#' @param unite Unité de mesure.
#' @param signe Ajouter un signe positif explicite.
#' @return Une chaîne de caractères.
#' @keywords internal
#' @noRd
.kpiv_format = function(x, unite = "", signe = FALSE) {
  if (is.na(x)) return("Non disponible")
  paste0(if (signe && x > 0) "+",
         format(x, trim = TRUE, scientific = FALSE,
                big.mark = "\u00a0", decimal.mark = ",", digits = 12),
         if (nzchar(unite)) paste0("\u00a0", unite))
}

#' Préparer une carte pour un KPI visuel
#' @param label Libellé de l'indicateur.
#' @param value Valeur affichée (texte).
#' @param dessin Élément SVG ou contenu graphique.
#' @param detail Commentaire facultatif.
#' @param h Poids relatif de hauteur.
#' @param url Adresse facultative du lien.
#' @param variante Classe CSS complémentaire.
#' @return Une balise HTML div ou a.
#' @keywords internal
#' @noRd
.kpiv_carte = function(label, value, dessin, detail = NULL, h = 1,
                        url = NULL, variante = NULL) {
  .kpiv_nombre(h, "h")
  if (h <= 0) stop("h doit \u00eatre strictement positif.", call. = FALSE)
  cliquable(
    htmltools::div(
      class = paste(c("kpi kpi-visuel", variante), collapse = " "),
      style = paste0("flex-grow:", h),
      htmltools::div(class = "kpi-label", label),
      htmltools::div(class = "kpi-visuel-dessin", dessin),
      htmltools::div(class = "kpi-value", value),
      if (!is.null(detail)) htmltools::div(class = "kpi-detail", detail)
    ), url = url, h = h
  )
}

#' Construire une ligne ou un arc de progression
#' @param d Chemin SVG.
#' @param color Couleur du trait.
#' @param ratio Fraction du chemin à afficher.
#' @param epaisseur Épaisseur du trait.
#' @return Une liste de deux balises path.
#' @keywords internal
#' @noRd
.kpiv_arc = function(d, color, ratio, epaisseur = 12) {
  htmltools::tagList(
    .kpiv_tag("path", d = d, fill = "none", stroke = "currentColor",
              `stroke-opacity` = 0.16, `stroke-width` = epaisseur,
              `stroke-linecap` = "round"),
    if (ratio > 0) .kpiv_tag("path", d = d, fill = "none", stroke = color,
                            `stroke-width` = epaisseur,
                            `stroke-linecap` = "round", pathLength = 100,
                            `stroke-dasharray` = paste0(format(100 * ratio,
                                scientific = FALSE, trim = TRUE, decimal.mark = "."), " 100"))
  )
}

# KPI publics ----------------------------------------------------------------

#' Afficher une jauge semi-circulaire
#'
#' @description Représente une valeur sur un intervalle numérique fermé.
#' @param label Libellé de l'indicateur.
#' @param value Valeur numérique comprise entre min et max.
#' @param min Borne inférieure.
#' @param max Borne supérieure, strictement supérieure à min.
#' @param color Couleur CSS de la jauge.
#' @param unite Unité affichée. NULL utilise un pourcentage uniquement
#'   lorsque l'intervalle vaut 0 à 100.
#' @param detail Commentaire facultatif.
#' @param h Poids relatif de hauteur, strictement positif.
#' @param url Adresse externe ou identifiant d'onglet facultatif.
#' @return Une balise HTML div ou a.
#' @family indicateurs
#' @export
#' @examples
#' kpi_jauge("Avancement", 72)
kpi_jauge = function(label, value, min = 0, max = 100,
                     color = "#2c7be5", unite = NULL,
                     detail = NULL, h = 1, url = NULL) {
  r = .kpiv_ratio(value, min, max)
  if (is.null(unite)) unite = if (min == 0 && max == 100) "%" else ""
  dessin = .kpiv_svg(
    .kpiv_arc("M 18 94 A 82 82 0 0 1 182 94", color, r, 14),
    vue = "0 0 200 106"
  )
  .kpiv_carte(label, .kpiv_format(value, unite), dessin, detail, h, url,
              variante = "kpi-visuel-jauge")
}

#' Afficher un anneau de progression
#'
#' @param label Libellé de l'indicateur.
#' @param value Valeur numérique comprise entre min et max.
#' @param min Borne inférieure.
#' @param max Borne supérieure, strictement supérieure à min.
#' @param color Couleur CSS de l'anneau.
#' @param unite Unité affichée. NULL utilise un pourcentage uniquement
#'   lorsque l'intervalle vaut 0 à 100.
#' @param detail Commentaire facultatif.
#' @param h Poids relatif de hauteur, strictement positif.
#' @param url Adresse externe ou identifiant d'onglet facultatif.
#' @return Une balise HTML div ou a.
#' @family indicateurs
#' @export
#' @examples
#' kpi_anneau("Complétude", 80)
kpi_anneau = function(label, value, min = 0, max = 100,
                      color = "#28a745", unite = NULL,
                      detail = NULL, h = 1, url = NULL) {
  r = .kpiv_ratio(value, min, max)
  if (is.null(unite)) unite = if (min == 0 && max == 100) "%" else ""
  dessin = .kpiv_svg(
    .kpiv_arc("M 100 12 A 48 48 0 1 1 100 108 A 48 48 0 1 1 100 12",
              color, r, 12),
    vue = "0 0 200 120"
  )
  .kpiv_carte(label, .kpiv_format(value, unite), dessin, detail, h, url)
}

#' Afficher un indicateur qualitatif en forme de visage
#'
#' @description Répartit une échelle orientée du moins favorable au plus
#'   favorable en cinq classes de largeur égale. La borne inférieure
#'   appartient à la première classe.
#' @param label Libellé de l'indicateur.
#' @param value Score numérique compris entre min et max.
#' @param min Borne inférieure.
#' @param max Borne supérieure.
#' @param color Couleur CSS du visage, ou NULL pour la couleur de la classe.
#' @param libelles Vecteur de cinq appréciations, de la moins favorable
#'   à la plus favorable.
#' @param detail Commentaire facultatif.
#' @param h Poids relatif de hauteur, strictement positif.
#' @param url Adresse externe ou identifiant d'onglet facultatif.
#' @return Une balise HTML div ou a.
#' @family indicateurs
#' @export
#' @examples
#' kpi_smiley("Satisfaction", 4, max = 5)
kpi_smiley = function(label, value, min = 0, max = 5, color = NULL,
                      libelles = c("Tr\u00e8s insatisfaisant", "Insatisfaisant",
                                   "Neutre", "Satisfaisant", "Tr\u00e8s satisfaisant"),
                      detail = NULL, h = 1, url = NULL) {
  r = .kpiv_ratio(value, min, max)
  stopifnot(is.character(libelles), length(libelles) == 5L, !anyNA(libelles))
  niveau = base::max(1L, base::min(5L, ceiling(5 * r)))
  if (is.null(color))
    color = c("#dc3545", "#e67e22", "#b58b22", "#57a773", "#28a745")[niveau]
  bouche = c("M 72 83 Q 100 47 128 83",
             "M 72 78 Q 100 58 128 78",
             "M 72 74 L 128 74",
             "M 72 69 Q 100 91 128 69",
             "M 72 65 Q 100 104 128 65")[niveau]
  dessin = .kpiv_svg(
    .kpiv_tag("circle", cx = 100, cy = 60, r = 48, fill = color,
              `fill-opacity` = .12, stroke = color, `stroke-width` = 3),
    .kpiv_tag("circle", cx = 83, cy = 48, r = 4, fill = color),
    .kpiv_tag("circle", cx = 117, cy = 48, r = 4, fill = color),
    .kpiv_tag("path", d = bouche, fill = "none", stroke = color,
              `stroke-width` = 4, `stroke-linecap` = "round"),
    vue = "0 0 200 120"
  )
  score = paste0(.kpiv_format(value), " / ", .kpiv_format(max),
                 if (min != 0) paste0(" (min. ", .kpiv_format(min), ")"))
  .kpiv_carte(label, libelles[niveau], dessin,
              htmltools::tagList(score, if (!is.null(detail))
                htmltools::tags$span(" \u00b7 ", detail)), h, url)
}

#' Afficher un feu tricolore
#'
#' @param label Libellé de l'indicateur.
#' @param statut État parmi ok, alerte, ko ou inconnu.
#' @param libelles Vecteur nommé donnant les libellés des quatre états.
#' @param colors Trois couleurs CSS dans l'ordre ko, alerte, ok.
#' @param detail Commentaire facultatif.
#' @param h Poids relatif de hauteur, strictement positif.
#' @param url Adresse externe ou identifiant d'onglet facultatif.
#' @return Une balise HTML div ou a.
#' @family indicateurs
#' @export
#' @examples
#' kpi_statut("Base DuckDB", statut = "ok")
kpi_statut = function(label, statut = c("ok", "alerte", "ko", "inconnu"),
                      libelles = c(ok = "Op\u00e9rationnel", alerte = "\u00c0 surveiller",
                                   ko = "Indisponible", inconnu = "Inconnu"),
                      colors = c("#dc3545", "#e9b949", "#28a745"),
                      detail = NULL, h = 1, url = NULL) {
  statut = match.arg(statut)
  stopifnot(is.character(colors), length(colors) == 3L, !anyNA(colors),
            is.character(libelles), all(c("ko", "alerte", "ok", "inconnu") %in% names(libelles)),
            !anyNA(libelles))
  actif = match(statut, c("ko", "alerte", "ok"), nomatch = 0L)
  dessin = .kpiv_svg(
    .kpiv_tag("rect", x = 75, y = 4, width = 50, height = 112, rx = 13,
              fill = "currentColor", `fill-opacity` = .14),
    lapply(seq_len(3L), function(i) {
      .kpiv_tag("circle", cx = 100, cy = 23 + (i - 1) * 37, r = 13,
                fill = colors[i], opacity = if (i == actif) 1 else .18)
    }), vue = "0 0 200 120"
  )
  .kpiv_carte(label, unname(libelles[statut]), dessin, detail, h, url)
}

#' Afficher une série temporelle sous forme de mini-graphique
#'
#' @description Les valeurs sont espacées régulièrement dans l'ordre fourni.
#'   Les valeurs manquantes créent des ruptures dans la courbe. L'échelle
#'   verticale s'adapte aux valeurs finies; aucune tendance favorable ou
#'   défavorable n'est présumée.
#' @param label Libellé de l'indicateur.
#' @param values Vecteur numérique contenant au moins deux observations,
#'   dont au moins une valeur finie. NA est accepté; Inf est refusé.
#' @param color Couleur CSS du trait.
#' @param unite Unité affichée.
#' @param detail Commentaire facultatif. En son absence, une évolution
#'   relative est affichée si le premier terme est positif et le dernier fini.
#' @param h Poids relatif de hauteur, strictement positif.
#' @param url Adresse externe ou identifiant d'onglet facultatif.
#' @return Une balise HTML div ou a.
#' @family indicateurs
#' @export
#' @examples
#' kpi_sparkline("Emploi", c(120, 122, 121, NA, 125, 128))
kpi_sparkline = function(label, values, color = "#2c7be5", unite = "",
                         detail = NULL, h = 1, url = NULL) {
  stopifnot(is.numeric(values), length(values) >= 2L,
            any(is.finite(values)), !any(is.infinite(values)))
  ok = which(is.finite(values))
  n = length(values)
  bornes = range(values[ok])
  x = seq(8, 192, length.out = n)
  y = rep(NA_real_, n)
  y[ok] = if (diff(bornes) == 0) 46 else
    82 - 72 * (values[ok] - bornes[1]) / diff(bornes)
  groupes = split(ok, cumsum(c(TRUE, diff(ok) != 1L)))
  dessins = lapply(groupes, function(i) {
    if (length(i) == 1L)
      return(.kpiv_tag("circle", cx = x[i], cy = y[i], r = 2.8, fill = color))
    .kpiv_tag("polyline",
              points = paste(sprintf("%.3f,%.3f", x[i], y[i]), collapse = " "),
              stroke = color, fill = "none", `stroke-width` = 2.5,
              `stroke-linejoin` = "round", `stroke-linecap` = "round")
  })
  dernier = values[n]
  if (is.null(detail) && is.finite(values[1]) && values[1] > 0 &&
      is.finite(dernier)) {
    variation = 100 * (dernier / values[1] - 1)
    if (is.finite(variation))
      detail = paste(.kpiv_format(round(variation, 1), "%", TRUE),
                     "depuis la premi\u00e8re observation")
  }
  dessin = .kpiv_svg(dessins, vue = "0 0 200 90")
  .kpiv_carte(label, .kpiv_format(dernier, unite), dessin, detail, h, url)
}

#' Comparer une valeur observée à un objectif
#'
#' @param label Libellé de l'indicateur.
#' @param value Valeur observée.
#' @param cible Valeur de référence.
#' @param min Borne inférieure de l'axe.
#' @param max Borne supérieure. NULL ajuste l'axe à la valeur et à la cible
#'   avec une marge de dix pour cent.
#' @param color Couleur CSS de la barre.
#' @param unite Unité affichée.
#' @param detail Commentaire facultatif.
#' @param h Poids relatif de hauteur, strictement positif.
#' @param url Adresse externe ou identifiant d'onglet facultatif.
#' @return Une balise HTML div ou a.
#' @family indicateurs
#' @export
#' @examples
#' kpi_objectif("Dossiers", 82, cible = 90, max = 100)
kpi_objectif = function(label, value, cible, min = 0, max = NULL,
                        color = "#2c7be5", unite = "", detail = NULL,
                        h = 1, url = NULL) {
  .kpiv_nombre(value, "value")
  .kpiv_nombre(cible, "cible")
  .kpiv_nombre(min, "min")
  if (is.null(max)) {
    amplitude = base::max(value, cible) - min
    max = if (amplitude > 0) min + 1.1 * amplitude else min + 1
  }
  r = .kpiv_ratio(value, min, max)
  t = .kpiv_ratio(cible, min, max)
  dessin = .kpiv_svg(
    .kpiv_tag("rect", x = 8, y = 25, width = 184, height = 30,
              fill = "currentColor", `fill-opacity` = .14, rx = 4),
    if (r > 0) .kpiv_tag("rect", x = 8, y = 25, width = 184 * r,
                         height = 30, rx = 4, fill = color),
    .kpiv_tag("line", x1 = 8 + 184 * t, y1 = 15,
              x2 = 8 + 184 * t, y2 = 65,
              stroke = "currentColor", `stroke-width` = 3),
    vue = "0 0 200 80"
  )
  cible_txt = paste("Cible :", .kpiv_format(cible, unite))
  .kpiv_carte(label, .kpiv_format(value, unite), dessin,
              htmltools::tagList(cible_txt, if (!is.null(detail))
                htmltools::tags$span(" \u00b7 ", detail)), h, url)
}

#' Afficher une évolution signée
#'
#' @description La flèche indique le signe de la variation. La couleur
#'   ne dépend pas automatiquement de ce signe.
#' @param label Libellé de l'indicateur.
#' @param value Variation numérique, positive, négative ou nulle.
#' @param unite Unité de la variation.
#' @param color Couleur CSS de la flèche.
#' @param detail Commentaire facultatif.
#' @param h Poids relatif de hauteur, strictement positif.
#' @param url Adresse externe ou identifiant d'onglet facultatif.
#' @return Une balise HTML div ou a.
#' @family indicateurs
#' @export
#' @examples
#' kpi_evolution("Fréquentation", 4.7, detail = "Par rapport à 2019")
#' kpi_evolution("Emploi", -1.2)
kpi_evolution = function(label, value, unite = "%", color = "#2c7be5",
                          detail = NULL, h = 1, url = NULL) {
  .kpiv_nombre(value, "value")
  d = if (value > 0) {
    "M 35 83 L 78 46 L 110 64 L 165 17 M 125 17 H 165 V 57"
  } else if (value < 0) {
    "M 35 17 L 78 54 L 110 36 L 165 83 M 125 83 H 165 V 43"
  } else {
    "M 35 50 H 165 M 137 22 L 165 50 L 137 78"
  }
  dessin = .kpiv_svg(.kpiv_tag("path", d = d, stroke = color, fill = "none",
              `stroke-width` = 6, `stroke-linecap` = "round",
              `stroke-linejoin` = "round"))
  .kpiv_carte(label, .kpiv_format(value, unite, signe = TRUE),
              dessin, detail, h, url)
}

#' Afficher une répartition en barre empilée
#'
#' @param label Libellé de l'indicateur.
#' @param values Vecteur numérique non négatif, de somme strictement positive.
#'   Les noms servent de libellés de catégories.
#' @param colors Vecteur de couleurs CSS recyclé si nécessaire.
#' @param unite Unité des valeurs d'origine.
#' @param detail Commentaire facultatif.
#' @param h Poids relatif de hauteur, strictement positif.
#' @param url Adresse externe ou identifiant d'onglet facultatif.
#' @return Une balise HTML div ou a.
#' @family indicateurs
#' @export
#' @examples
#' kpi_repartition("Dossiers", c(Traites = 750, "En cours" = 312,
#'                              "A traiter" = 188))
kpi_repartition = function(label, values,
                            colors = c("#2c7be5", "#28a745", "#e9a23c",
                                       "#8b5cf6", "#d65d81", "#149eaa"),
                            unite = "", detail = NULL, h = 1, url = NULL) {
  stopifnot(is.numeric(values), length(values) > 0L,
            all(is.finite(values) & values >= 0),
            is.finite(sum(values)), sum(values) > 0,
            is.character(colors), length(colors) > 0L, !anyNA(colors))
  total = sum(values)
  parts = values / total
  noms = names(values)
  if (is.null(noms)) noms = paste("Cat\u00e9gorie", seq_along(values))
  vide = is.na(noms) | !nzchar(noms)
  noms[vide] = paste("Cat\u00e9gorie", which(vide))
  colors = rep_len(colors, length(values))
  debut = c(0, utils::head(cumsum(parts), -1L))
  bar = .kpiv_svg(lapply(seq_along(values), function(i) {
    if (parts[i] > 0)
      .kpiv_tag("rect", x = 200 * debut[i], y = 3, width = 200 * parts[i],
                height = 18, fill = colors[i])
  }), vue = "0 0 200 24")
  legende = htmltools::div(
    class = "kpi-visuel-legende",
    lapply(seq_along(values), function(i) {
      htmltools::div(class = "kpi-visuel-item",
        htmltools::span(class = "kpi-visuel-puce",
                        style = paste0("background:", colors[i]), `aria-hidden` = "true"),
        htmltools::span(noms[i]),
        htmltools::span(class = "kpi-visuel-part",
                       paste0(.kpiv_format(values[i], unite), " (",
                              .kpiv_format(round(100 * parts[i], 1), "%"), ")")))
    })
  )
  .kpiv_carte(label, .kpiv_format(total, unite), bar,
              htmltools::tagList(legende, detail), h, url,
              variante = "kpi-visuel-repartition")
}
