# Intégrer le code dans un package R

Ce répertoire est un lot de fichiers à intégrer dans un package existant, pas un package installable indépendant.

Copier dans le package :
- R/00_functions_dash.R (remplace le script historique et sa version roxygen2 ; ne pas conserver deux définitions des mêmes fonctions) ;
- inst/assets/css1.css et inst/assets/tabs.js (ressources d'origine, inchangées) ;
- tools/test_dashboard.R (facultatif, vérification depuis le REPL).

Renommages : box → dash_box, col → dash_col, row → dash_row, y compris dans les scripts utilisateurs. Les classes CSS ne changent pas.

À la racine du package, dans R :

```r
for (p in c("base64enc", "bibtex", "flextable", "grDevices", "htmltools",
            "tools", "utils"))
  usethis::use_package(p)
for (p in c("commonmark", "markdown"))
  usethis::use_package(p, type = "Suggests")

devtools::document()
devtools::load_all()
source("tools/test_dashboard.R")
devtools::check()
```

Vérifier R >= 4.1 dans DESCRIPTION (pipe natif), et Encoding: UTF-8.
Le nom du package est identifié automatiquement à partir de son namespace ; après installation, inst/assets devient assets.
Si le fichier est chargé par source() hors package, le répertoire courant doit contenir inst/assets, ou il faut fournir css_file et js_file explicitement. Les fonctions importées devront alors être disponibles dans la session.

Exemple :

```r
tabs = list(
  Accueil = dash_row(dash_col(dash_box(kpi("Population", 1000), title = "Indicateur"))),
  Notes = dash_box("Documentation")
)
f = build_dashboard(tabs, file = "/tmp/dashboard.html", scroll = "Notes")
browseURL(f)
```

Le CSS et le JavaScript propres au tableau de bord sont intégrés dans le fichier HTML. Les dépendances de widgets éventuels peuvent être stockées dans un dossier lib adjacent.

Limite de vérification : R n'étant pas installé dans l'environnement de travail, les tests R fournis n'ont pas été exécutés.
