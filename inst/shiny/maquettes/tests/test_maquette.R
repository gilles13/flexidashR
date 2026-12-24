# A lancer depuis le répertoire de l'application : Rscript tests/test_maquette.R
source("R/maquette.R")
c = charger_collections()
p = c$profils[c$profils$id == "analyses", ]
s = c$socles$analyses
stopifnot(nrow(s) == 11L, nrow(c$socles$flash) == 11L,
          identical(valider(s, p, s), s))
m = valider(lire_csv("exemples/analyse159.csv"), p, s)
stopifnot(nrow(m) == 26L)
r = case_libre(s, p, 2L)
stopifnot(r$x == 1L, r$y == 1L, r$w == 4L, r$h == 12L)
ok = data.frame(page=2L,case="figure1",x=5L,y=1L,w=8L,h=30L,type="figure",ncol=1L)
stopifnot(nrow(valider(rbind(s,ok),p,s)) == 12L)
echec = function(x) inherits(try(valider(x,p,s),silent=TRUE),"try-error")
stopifnot(echec(rbind(s,transform(ok,x=1L,page=1L))),
          echec(rbind(s,transform(ok,w=3L))),
          echec(rbind(s,transform(ok,x=9L))),
          echec(rbind(s,transform(ok,case="texte"))),
          echec(s[-1,]))
f = tempfile(fileext=".csv")
write.table(m,f,sep=";",quote=FALSE,row.names=FALSE,col.names=TRUE)
stopifnot(identical(valider(lire_csv(f),p,s),m))
unlink(f)
cat("Tests de maquette : OK\n")
