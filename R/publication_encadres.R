#' Lister les types d'encadrés éditoriaux
#' @return Vecteur nommé associant les types aux titres par défaut.
#' @keywords internal
#' @noRd
.pub_types_encadres = function() {
  c(sources = "Sources", methode = "M\u00e9thode",
    definitions = "D\u00e9finitions",
    en_savoir_plus = "Pour en savoir plus",
    encadre_bleu = "Encadr\u00e9")
}

#' Préparer un encadré de publication
#'
#' @param texte Texte ou balise HTML à insérer.
#' @param fichier Chemin d'un fichier texte ou Markdown.
#' @param titre Titre personnalisé. NULL utilise le titre par défaut.
#' @param markdown Convertir le texte Markdown en HTML.
#' @param taille Taille du texte en points.
#' @param taille_titre Taille du titre en points.
#' @param interligne Multiplicateur de l'interligne.
#' @param espacement Espacement entre paragraphes en millimètres.
#'
#' @details
#' Lorsque les paramètres typographiques valent NULL,
#' les valeurs définies dans le CSS sont conservées.
#'
#' @return Objet de classe publication_encadre.
#' @family publication
#' @export
publication_encadre = function(texte = NULL, fichier = NULL,
                               titre = NULL, markdown = TRUE,
                               taille = NULL, taille_titre = NULL,
                               interligne = NULL, espacement = NULL) {
  if (!is.null(texte) && !is.null(fichier))
    stop("Fournir texte ou fichier, pas les deux.", call. = FALSE)
  contenu = if (is.null(texte) && is.null(fichier)) NULL else
    if (inherits(texte, c("shiny.tag", "shiny.tag.list", "html"))) {
      texte
    } else {
      publication_texte(
        texte = texte,
        fichier = fichier,
        markdown = markdown
      )
    }
  structure(
    list(
      titre = titre,
      contenu = contenu,
      taille = taille,
      taille_titre = taille_titre,
      interligne = interligne,
      espacement = espacement
    ),
    class = "publication_encadre"
  )
}

#' Générer le HTML d'un encadré éditorial
#'
#' @param x Contenu ou objet publication_encadre.
#' @param type Type de case défini dans le template.
#' @return Balise HTML de l'encadré.
#' @keywords internal
#' @noRd
.pub_encadre_html = function(x, type) {
  titre = unname(.pub_types_encadres()[type])
  taille = taille_titre = NULL
  interligne = espacement = NULL
  if (inherits(x, "publication_encadre")) {
    if (!is.null(x$titre))
      titre = x$titre
    taille = x$taille
    taille_titre = x$taille_titre
    interligne = x$interligne
    espacement = x$espacement
    x = x$contenu
  }
  htmltools::div(
    class = "pub-note",
    if (!is.null(titre) && nzchar(titre))
      htmltools::tags$h3(
        class = "pub-note-titre",
        style = if (!is.null(taille_titre))
          paste0("font-size:", taille_titre, "pt;"),
        htmltools::span("\u25b8"),
        titre
      ),
    htmltools::div(
      class = "pub-note-texte",
      style = paste0(
        if (!is.null(taille))
          paste0("font-size:", taille, "pt;"),
        if (!is.null(interligne))
          paste0("--pub-interligne:", interligne, ";"),
        if (!is.null(espacement))
          paste0("--pub-espacement:", espacement, "mm;")
      ),
      `data-interligne` = interligne,
      `data-espacement` = espacement,
      .pub_contenu(x, "texte")
    )
  )
}
