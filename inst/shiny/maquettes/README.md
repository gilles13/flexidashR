# Atelier de maquettes flexidashR

Petit éditeur Shiny autonome : une seule dépendance R directe, shiny.
Aucune dépendance JavaScript supplémentaire, aucun CDN ajouté par l'application.
Les contenus (texte, images, graphiques et logos) restent injectés ensuite
dans flexidashR. Les rectangles de cet atelier décrivent seulement la maquette.

## Lancer

Décompresser l'archive, puis dans R :

```r
install.packages("shiny") # uniquement si nécessaire
shiny::runApp("editeur-flexidashR", launch.browser = TRUE)
```

Le chemin est celui du dossier décompressé. L'application n'exige pas que
flexidashR soit installé ; il faut flexidashR pour exploiter le CSV exporté.

## Composer

- Choisir une collection, puis une page. Les cases grises du socle
  (en-tête, chapo, visuel et colophon de la dernière page) sont verrouillées.
- Choisir un type et dessiner un rectangle dans une zone libre de la page.
  La largeur est aimantée aux colonnes du flux (4 unités en 3 colonnes,
  6 en 2 colonnes, 12 en 1 colonne). La hauteur est réglable à une ligne près.
- Ou cliquer sur Ajouter automatiquement : première zone libre de 12 lignes
  sur une colonne de texte. Si aucune zone ne convient, dessiner une case.
- Cliquer sur une case ou son nom à droite ; glisser pour déplacer, utiliser
  la poignée en bas à droite pour redimensionner. Le panneau de droite permet
  aussi de modifier précisément le nom, les coordonnées, le type et le
  nombre de colonnes internes (ce dernier n'est pas le nombre de colonnes
  du flux). Appliquer valide les changements.
- Les cases invalides (chevauchement, hors page, nom dupliqué, occupation
  partielle d'une colonne du flux) sont rejetées. Les six petites cases
  réglementaires sont validées collectivement.
- Annuler restaure jusqu'à 30 modifications de la collection courante.
  Les brouillons de chaque collection sont gardés en mémoire pendant la
  session. Exporter le CSV pour une conservation durable.
- Importer un CSV existant après avoir choisi sa collection ; sa géométrie
  doit respecter le socle configuré. L'exemple analyse159.csv est fourni.

## Collections

Les profils « Insee Analyses » (4 pages, 3 colonnes) et « Insee Flash »
(2 pages, 2 colonnes) sont des propositions éditables, pas des chartes
institutionnelles certifiées. Le socle Analyses reprend les coordonnées
de la maquette analyse159 déjà utilisée avec flexidashR.
Flash utilise des dimensions indicatives. Les deux utilisent la feuille
analyse159.css comme point de départ ; tu peux affecter des CSS distincts.

Pour ajouter une collection, arrêter l'application, puis :

1. Ajouter une ligne à collections.csv (séparateur point-virgule, UTF-8).
   Colonnes : id (identifiant unique), libelle, pages, lignes, ncol
   (colonnes de texte : 1 à 3), theme (charte flexidashR), css (nom de feuille).
   Par exemple : `notes;Notes de conjoncture;6;120;3;analyses;notes.css`.
2. Dans socles.csv, copier les 11 lignes d'un profil existant et modifier
   collection, page et les coordonnées. Les cinq cases d'en-tête
   (logo1, titre, bandeau, logo2, chapo) doivent rester sur la première page.
   Les six cases pied_* doivent être sur la dernière page.
   Ajouter d'autres cases fixes si la collection les impose.
3. Relancer Shiny. Les fichiers de configuration sont vérifiés au démarrage.

La grille est de 12 colonnes techniques, avec un nombre de lignes
configurable (96 par défaut). Le CSS de publication détermine les dimensions
réelles, distinctes de l'aperçu proportionnel A4 de cet éditeur.
Pour déplacer une case obligatoire, modifier ses coordonnées dans socles.csv.

## Exploiter le CSV

Colonnes strictement identiques à celles du moteur :
page;case;x;y;w;h;type;ncol

Lignes, pages et colonnes commencent à 1. Le CSV ne contient pas de case
texte : en mode flux les espaces libres reçoivent le corps du Markdown.

L'éditeur affiche automatiquement un appel R adapté au profil, par exemple :

```r
flexidashR::publication_html(
  template = "maquette.csv",
  contenus = list(),
  flux = TRUE,
  lignes = 96, ncol = 3, pages_min = 4,
  css_file = system.file("assets", "analyse159.css", package = "flexidashR"),
  brouillon = TRUE
)
```

Utiliser le chemin réel du CSV téléchargé et du CSS en vigueur.
Une liste vide affiche les réservations en brouillon. Pour produire,
renseigner les cases et ajouter texte = publication_texte(fichier = "...").
Une réservation non alimentée peut être libérée par le moteur de flux :
il faut notamment alimenter toutes les cases contiguës du socle ou
laisser une géométrie collective valide. Le moteur de publication doit
inclure la correction d'alignement collectif du colophon
(.pub_alignement_flux) et les nouveaux types d'encadrés.

Les 2 ou 4 pages constituent le cadre de l'édition. pages_min est un
minimum dans publication_html : si le texte déborde, le moteur peut
encore ajouter des pages. L'atelier ne mesure pas le texte réel.

## Intégration facultative au package

Copier le dossier sous inst/shiny/maquettes dans flexidashR. Ajouter une
fonction publique (avec documentation roxygen2) :

```r
#' Ouvrir l'atelier de maquettes de publication
#' @return Application Shiny ouverte dans le navigateur.
#' @export
publication_editeur = function() {
  if (!requireNamespace("shiny", quietly = TRUE))
    stop("Installer le package shiny.")
  dossier = system.file("shiny", "maquettes", package = "flexidashR")
  if (!nzchar(dossier)) stop("Atelier introuvable.")
  shiny::runApp(dossier, launch.browser = TRUE)
}
```

Ajouter shiny à Suggests et régénérer NAMESPACE avec devtools::document().

## Tests

Depuis le dossier de l'application :

```sh
Rscript tests/test_maquette.R
node tests/test_geometry.js
```

Node sert uniquement aux tests, pas à l'exécution de Shiny.
Les tests JS et les vérifications indépendantes des CSV ont réussi.
R/Shiny n'étant pas installé dans l'environnement de création, le
lancement de l'application et les tests R restent à effectuer localement.
