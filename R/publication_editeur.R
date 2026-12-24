#' Ouvrir l'éditeur de maquettes de publication
#'
#' @description Lance une application Shiny permettant de composer
#' interactivement des maquettes de publication compatibles avec flexidashR.
#'
#' @param ... Arguments supplémentaires transmis à shiny::runApp().
#' @return Application Shiny ouverte dans le navigateur.
#' @family publication
#' @export
publication_editeur = function(...) {
  if (!requireNamespace("shiny", quietly = TRUE))
    stop("Le package shiny doit \u00eatre install\u00e9.", call. = FALSE)
  dossier = system.file(
    "shiny", "maquettes",
    package = "flexidashR"
  )
  if (!nzchar(dossier))
    stop("L'\u00e9diteur de maquettes est introuvable.", call. = FALSE)
  shiny::runApp(dossier, launch.browser = TRUE, ...)
}
