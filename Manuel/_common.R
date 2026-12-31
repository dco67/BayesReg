# _common.R — chargé au début de chaque chapitre
suppressMessages(source("_moteur.R", encoding = "UTF-8"))
knitr::opts_chunk$set(dev = "ragg_png", dpi = 200, fig.width = 7, fig.height = 3.6, out.width = "100%")
theme_set(theme_minimal(base_size = 12) + theme(panel.grid.minor = element_blank(), legend.position = "bottom"))
COUL <- list(post = "#125c88", prior = "#8a8f98", zone = "#9ad3d3", seuil = "#b85b27", ic = "#087e83", point = "#125c88", pred = "#a45f00", mco = "#5b6670")
nb <- function(x, d = 2) fmt(x, d)                                  # nombre en texte
nbm <- function(x, d = 2) gsub("−", "-", gsub(",", "{,}", fmt(x, d), fixed = TRUE))   # nombre en mathématiques
bfm <- function(lb) fmt_bf(lb)
# Cas de référence : « Une pente prometteuse, mais de quelle ampleur ? », r = 0,354
G <- 2026L
REF <- scenarios$modeste
ST <- statistiques(resumer(REF$x, REF$y))
FIT <- ajuster(ST, R_DEFAUT)
RES <- resultats(FIT, REF$seuil)
OLS <- mco(ST)
# Analyse complète d'un scénario (éventuellement sans certaines observations)
analyser <- function(k, r = R_DEFAUT, sans = NULL, seuil = scenarios[[k]]$seuil, niveau = 0.95) {
  c <- scenarios[[k]]; x <- c$x; y <- c$y; if (!is.null(sans)) { x <- x[-sans]; y <- y[-sans] }
  s <- statistiques(resumer(x, y)); f <- ajuster(s, r)
  list(c = c, x = x, y = y, st = s, f = f, z = resultats(f, seuil, niveau), m = mco(s, niveau))
}
