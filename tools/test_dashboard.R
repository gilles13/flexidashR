# À exécuter après devtools::load_all() depuis la racine du package :
# source("tools/test_dashboard.R")

setwd("~/repogit/flexidashR/")
devtools::load_all()
# devtools::install()
devtools::document()
# devtools::test()
devtools::check()
publication_editeur()

pathProject = "~/Documents/wip/insee/etude"
setwd(pathProject)

# publication_html(
#   template = "flux",
#   contenus = list(
#     titre = "Une étude super",
#     chapo = "Présentation de l'étude...",
#     texte = 
#       publication_texte(
#        fichier = file.path(params$dir_in, "texte.md")
#        ),
#     figure1 =
#        file.path(params$dir_out, "img/map_01.png"),
#     figure2 =
#        file.path(params$dir_out, "img/pind21_01.png"),
#     encadre1 = 
#       publication_texte(
#        fichier = file.path(params$dir_in, "definitions.md")
#       )
#   ),
#   ncol = 3,
#   file = "/tmp/publication.html"
# #   file = NULL
# )
# browseURL("/tmp/publication.html")

contenus = list(
  logo1 = logo_pub(file.path(params$dir_in, "assets/logos/logo_insee_mesurer.png")),
  titre = "2.6 milliards de m³ d'eau prélevés du milieu naturel en 2022",
  bandeau = "Insee Analyses Provence-Alpes-Côte d'Azur • n° 159 • Juillet 2026",
  logo2 = 
      logo_pub(file.path(params$dir_in, "assets/logos/logo_chapo.png")),
  chapo = 
      publication_texte(
                        fichier = file.path(params$dir_in, "chapo.md"),
                        taille = 9.8
                        ),
  partenaires_titre = "En partenariat avec :",
  partenaire1 =
      logo_pub(
               file.path(params$dir_in, "assets/logos/logo_pref_paca.png")),
  partenaire2 = 
      logo_pub(
               file.path(params$dir_in, "assets/logos/logo_region_vert.jpg")),
  texte = 
      publication_texte(
                        fichier = file.path(params$dir_in, "texte.md"),
                        taille = 8.5
                        ),
  encadre1 =
      publication_encadre(
          fichier = file.path(params$dir_in, "encadre.md"),
          titre = "Encadré partenaires : La politique de l'eau en région",
          taille = 7.5,
          taille_titre = 10,
          interligne = 1.1,
          espacement = 0.5
          ),
  figure1 =
      publication_figure(
       file.path(params$dir_out, "img/fig_01.png"),
       titre = "Répartition des volumes d’eau aux lieux de prélèvement et d’utilisation et répartition de la population par département en 2022",
       source = "Insee, tkt"
      ),
  figure2 =
      publication_figure(
       file.path(params$dir_out, "img/fig_02.png"),
       titre = "Évolution journalière de la part de la surface de Provence-Alpes-Côte d’Azur concernée par des restrictions des usages de l’eau superficielle entre 2013 et 2023"
      ),
  figure3 =
      publication_figure(
       file.path(params$dir_out, "img/fig_03.png"),
       titre = "État écologique des masses d’eau de surface de Provence-Alpes-Côte d’Azur en 2022"
       ),
  # Page 4
  auteurs = "Gilles Fidani, Olivier Sanzeri (Insee)",
  donnees = htmltools::tags$a(
    href = "https://www.insee.fr",
    target = "_blank",
    "Retrouvez les données associées à cette publication"
  ),
  sources = 
      publication_encadre(
          fichier = file.path(params$dir_in, "sources.md"),
          taille = 7.3
          ),
  methodes = 
      publication_encadre(
         fichier = file.path(params$dir_in, "methode.md"),
         taille = 7.3
         ),
  definitions = 
      publication_encadre(
         fichier = file.path(params$dir_in, "definitions.md"),
         taille = 7,
         espacement = 0.6,
         interligne = 1.25
         ),
  bibliographie =
      publication_encadre(
         fichier = file.path(params$dir_in, "pesp.md"),
         taille = 7,
         espacement = 0.3,
         interligne = 1.25
         ),
  # Mentions finales
  pied_adresse = 
      publication_texte(
         fichier = file.path(params$dir_in, "adresse.md")),
  pied_direction = 
      publication_texte(
         fichier = file.path(params$dir_in, "dir.md")),
  pied_contact = 
      publication_texte(
         fichier = file.path(params$dir_in, "contact.md")),
  pied_issn = 
      publication_texte(
         fichier = file.path(params$dir_in, "issn.md")),
  pied_qr =
      logo_pub(
         f = file.path(params$dir_in, "assets/logos/logo_qrcode.png")
               ),
  pied_logo = 
      logo_pub(
         f = file.path(params$dir_in, "assets/logos/logo_insee.png")
      )
)
publication_html(
  template = "analyse159",
  contenus = contenus,
  flux = TRUE,
  ncol = 3,
  lignes = 96,
  theme = "analyses",
  css_file = "~/repogit/flexidashR/inst/assets/analyse159.css",
  file = "/tmp/ia159.html",
  brouillon = FALSE
)
browseURL("/tmp/ia159.html")


contenus = remplir_maquette("~/Downloads/analysesGF.csv")

publication_html(
  template = "~/Downloads/analysesGF.csv",
  contenus = contenus,
  flux = TRUE,
  lignes = 96,
  ncol = 3,
  pages_min = 4,
  file = "/tmp/test.html",
  css_file = system.file("assets", "analyse159.css", package = "flexidashR")
)
browseURL("/tmp/test.html")



contenus = remplir_maquette(
  "~/Downloads/analysesGF.csv",
  images = c(
    logo1 = "input/assets/logos/logo_insee_mesurer.png",
    logo2 = "input/assets/logos/logo_chapo.png"
  ),
  taille_boites = 7,
  taille_texte = 8.7,
  interligne = 1.15,
  espacement = 0.8,
  remplissage_flux = 1,
  remplissage = 0.82,
  graine = 123
)


publication_html(
  template = "~/Downloads/analysesGF.csv",
  contenus = contenus,
  flux = TRUE,
  lignes = 96,
  ncol = 3,
  pages_min = 4,
  file = "/tmp/test.html",
  css_file = system.file("assets", "analyse159.css", package = "flexidashR")
)
browseURL("/tmp/test.html")
