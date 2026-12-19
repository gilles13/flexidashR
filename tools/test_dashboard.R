# À exécuter après devtools::load_all() depuis la racine du package :
# source("tools/test_dashboard.R")

setwd("~/repogit/flexidashR/")
devtools::load_all()
devtools::document()
devtools::test()
devtools::check()

