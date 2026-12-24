# Moteur indépendant de Shiny ; coordonnées identiques à flexidashR.
champs = c("page", "case", "x", "y", "w", "h", "type", "ncol")
types = c("Figure" = "figure", "Tableau" = "tableau",
          "Encadré" = "encadre_bleu", "Sources" = "sources",
          "Méthode" = "methode", "Définitions" = "definitions",
          "Pour en savoir plus" = "en_savoir_plus", "Bloc libre" = "encadre",
          "Intertitre" = "intertitre", "Titre" = "titre", "Chapo" = "chapo")

lire_csv = function(f) {
  read.csv2(f, fileEncoding = "UTF-8", stringsAsFactors = FALSE,
            check.names = FALSE, colClasses = "character", na.strings = "")
}

entiers = function(x, nom) {
  v = suppressWarnings(as.numeric(x))
  if (anyNA(v) || any(!is.finite(v)) || any(v != floor(v)) ||
      any(v < 1 | v > .Machine$integer.max))
    stop("Entiers positifs attendus : ", nom, call. = FALSE)
  as.integer(v)
}

normaliser = function(m) {
  if (!all(champs %in% names(m)))
    stop("Colonnes attendues : ", paste(champs, collapse = ", "), call. = FALSE)
  m = m[, champs, drop = FALSE]
  for (n in c("page", "x", "y", "w", "h", "ncol"))
    m[[n]] = entiers(m[[n]], n)
  m$case = as.character(m$case)
  m$type = as.character(m$type)
  m = m[order(m$page, m$y, m$x, m$case), , drop = FALSE]
  rownames(m) = NULL
  m
}

valider = function(m, profil, socle = NULL) {
  m = normaliser(m)
  if (anyNA(m$case) || any(!grepl("^[A-Za-z][A-Za-z0-9_]*$", m$case)) ||
      anyDuplicated(m$case) || any(m$case == "texte"))
    stop("Noms de cases uniques, sans espace ni accent (texte est réservé au flux).", call. = FALSE)
  if (anyNA(m$type) || any(!m$type %in% unname(types)))
    stop("Type de case inconnu.", call. = FALSE)
  if (any(m$page > profil$pages | m$x + m$w - 1 > 12 |
          m$y + m$h - 1 > profil$lignes | m$ncol > 3))
    stop("Une case sort de la grille ou ncol dépasse 3.", call. = FALSE)
  if (!is.null(socle)) {
    socle = normaliser(socle)
    i = match(socle$case, m$case)
    if (anyNA(i) || !identical(normaliser(m[i, , drop = FALSE]), socle))
      stop("Les cases obligatoires doivent conserver les coordonnées et types de la collection.", call. = FALSE)
  }
  unite = 12L / profil$ncol
  for (p in seq_len(profil$pages)) {
    occ = matrix("", nrow = profil$lignes, ncol = 12)
    for (i in which(m$page == p)) {
      rr = seq.int(m$y[i], length.out = m$h[i])
      cc = seq.int(m$x[i], length.out = m$w[i])
      avant = unique(as.vector(occ[rr, cc, drop = FALSE]))
      avant = avant[nzchar(avant)]
      if (length(avant))
        stop("Chevauchement page ", p, " : ", m$case[i], " / ",
             paste(avant, collapse = ", "), call. = FALSE)
      occ[rr, cc] = m$case[i]
    }
    # Validation collective : les six cases du colophon sont admises.
    for (j in seq_len(profil$ncol)) {
      cc = seq.int((j - 1L) * unite + 1L, length.out = unite)
      n = rowSums(occ[, cc, drop = FALSE] != "")
      if (any(n > 0 & n < unite))
        stop("Page ", p, " : les réservations doivent couvrir des colonnes de texte entières.",
             call. = FALSE)
    }
  }
  m
}

charger_collections = function(dossier = ".") {
  p = lire_csv(file.path(dossier, "collections.csv"))
  s = lire_csv(file.path(dossier, "socles.csv"))
  req = c("id", "libelle", "pages", "lignes", "ncol", "theme", "css")
  stopifnot(all(req %in% names(p)), "collection" %in% names(s), nrow(p) > 0)
  for (n in c("pages", "lignes", "ncol")) p[[n]] = entiers(p[[n]], n)
  if (anyNA(p$id) || anyDuplicated(p$id) || any(!grepl("^[a-z][a-z0-9_]*$", p$id)) ||
      anyNA(p$libelle) || any(p$ncol > 3 | p$lignes > 240 | p$pages > 30) ||
      anyNA(s$collection) || any(!s$collection %in% p$id) ||
      anyNA(p$theme) || any(!p$theme %in% c("analyses","deux_colonnes","graphiques","modulaire")) ||
      anyNA(p$css))
    stop("Configuration de collections invalide.", call. = FALSE)
  oblig = c("logo1", "titre", "bandeau", "logo2", "chapo", "pied_adresse",
            "pied_direction", "pied_contact", "pied_issn", "pied_qr", "pied_logo")
  socles = setNames(lapply(seq_len(nrow(p)), function(i) {
    pr = p[i, , drop = FALSE]
    m = valider(s[s$collection == pr$id, , drop = FALSE], pr)
    if (!all(oblig %in% m$case) ||
        any(m$page[match(oblig[1:5], m$case)] != 1L) ||
        any(m$page[match(oblig[6:11], m$case)] != pr$pages))
      stop("Socle incomplet ou mal placé : ", pr$id, call. = FALSE)
    m
  }), p$id)
  list(profils = p, socles = socles)
}

nouveau_nom = function(m, type) {
  racine = switch(type, encadre_bleu = "encadre", en_savoir_plus = "bibliographie",
                  methode = "methodes", type)
  i = 1L
  while (paste0(racine, i) %in% m$case) i = i + 1L
  paste0(racine, i)
}

case_libre = function(m, profil, page, h = 12L) {
  u = 12L / profil$ncol
  h = min(h, profil$lignes)
  occ = matrix(FALSE, profil$lignes, 12)
  for (i in which(m$page == page))
    occ[seq.int(m$y[i], length.out = m$h[i]),
        seq.int(m$x[i], length.out = m$w[i])] = TRUE
  # Lecture visuelle : haut vers bas, puis gauche vers droite.
  for (y in seq_len(profil$lignes - h + 1L))
    for (x in seq.int(1L, 12L, by = u))
      if (!any(occ[seq.int(y, length.out = h), seq.int(x, length.out = u)]))
        return(list(x = x, y = y, w = u, h = h))
  NULL
}
