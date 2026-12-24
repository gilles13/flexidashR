#' Vérifier l'alignement collectif des réservations dans le flux
#'
#' @description Autorise plusieurs petites cases côte à côte si leur union
#'   occupe entièrement une colonne de texte à chaque ligne. Cela permet
#'   notamment les six sous-cases du pied de page éditorial.
#' @param m Maquette validée, sans chevauchement.
#' @param ncol Nombre de colonnes du flux (1, 2 ou 3).
#' @param lignes Nombre de lignes de la grille.
#' @return Vecteur logique de longueur un, invisiblement TRUE si valide.
#' @keywords internal
#' @noRd
.pub_alignement_flux = function(m, ncol, lignes) {
  unite = 12L / ncol
  for (p in unique(m$page)) {
    g = matrix(FALSE, nrow = lignes, ncol = 12L)
    for (i in which(m$page == p)) {
      rr = seq.int(m$y[i], m$y[i] + m$h[i] - 1L)
      cc = seq.int(m$x[i], m$x[i] + m$w[i] - 1L)
      g[rr, cc] = TRUE
    }
    for (j in seq_len(ncol)) {
      cc = seq.int((j - 1L) * unite + 1L, j * unite)
      n = rowSums(g[, cc, drop = FALSE])
      if (any(n > 0L & n < unite))
        stop("Page ", p, ", colonne ", j,
             " : les r\u00e9servations doivent couvrir une colonne enti\u00e8re ",
             "\u00e0 chaque ligne, individuellement ou ensemble.",
             call. = FALSE)
    }
  }
  invisible(TRUE)
}
