# global.R — BayesReg : moteur de calcul (partagé par l'application et le manuel)
#
# Modèle (Liang et al., 2008 ; Rouder et Morey, 2012 ; package BayesFactor) :
#   y_i = alpha + beta (x_i - xbar) + e_i,   e_i ~ N(0, sigma^2)
#   a priori : p(alpha) uniforme, p(sigma^2) proportionnel à 1/sigma^2 (identiques sous H0 et H1)
#   H1 : theta = beta * s_x / sigma ~ Cauchy(0, r),  s_x^2 = Sxx / n   (pente standardisée)
#        écrit comme un mélange : beta | g, sigma ~ N(0, g sigma^2 / Sxx),  g ~ InvGamma(1/2, n r^2 / 2)
#   H0 : beta = 0
# Facteur de Bayes exact (intégrale unidimensionnelle sur g), identique à BayesFactor::linearReg.R2stat.
# Lois a posteriori : mélanges sur une grille de g ; pour g fixé, beta et les prédictions suivent
# des lois de Student à n − 1 degrés de liberté. Aucun tirage aléatoire : les résultats sont exacts.

library(shiny)
library(ggplot2)

R_DEFAUT <- sqrt(2) / 4
ECHELLES_R <- c("Moyenne (0,354)" = sqrt(2) / 4, "Large (0,5)" = 1 / 2, "Très large (0,707)" = sqrt(2) / 2)

# ---------- Mise en forme française ----------
fmt <- function(x, d = 2) {
  out <- formatC(x, digits = d, format = "f", decimal.mark = ",", big.mark = " ")
  out <- sub("^-", "−", out)
  out[out %in% c(paste0("−", formatC(0, digits = d, format = "f", decimal.mark = ",")))] <- formatC(0, digits = d, format = "f", decimal.mark = ",")
  out
}
pct <- function(x, d = 1) {
  vapply(x, function(v) if (is.na(v)) "—" else if (v < 5e-4) "< 0,1 %" else if (v > 0.9995) "> 99,9 %"
    else paste0(formatC(100 * v, digits = d, format = "f", decimal.mark = ","), " %"), character(1))
}
fnum <- function(x) fmt_axe(round(x, 2))
fhaut <- function(v) if (v < 0.001) sci_fr(v) else fmt(v, 3)
intervalle <- function(v, d = 2) paste0("[", fmt(v[1], d), " ; ", fmt(v[2], d), "]")
fmt_axe <- function(v) ifelse(is.na(v), NA_character_, sub("^-", "−", sub("\\.", ",", format(v, trim = TRUE, drop0trailing = TRUE, scientific = FALSE))))
sci_fr <- function(x, d = 2) {
  e <- floor(log10(abs(x))); m <- x / 10^e
  paste0(formatC(m, digits = d, format = "f", decimal.mark = ","), " × 10", exposant(e))
}
exposant <- function(k) {
  ch <- c("0" = "⁰", "1" = "¹", "2" = "²", "3" = "³", "4" = "⁴", "5" = "⁵",
          "6" = "⁶", "7" = "⁷", "8" = "⁸", "9" = "⁹", "-" = "⁻")
  paste(ch[strsplit(as.character(k), "")[[1]]], collapse = "")
}
fmt_bf <- function(log_bf) {
  bf <- exp(log_bf)
  if (!is.finite(log_bf)) return(if (log_bf > 0) "> 10³⁰⁰" else "< 10⁻³⁰⁰")
  if (bf >= 1000 || bf < 0.001) return(sci_fr(bf))
  if (bf >= 100) return(fmt(bf, 0))
  if (bf >= 10) return(fmt(bf, 1))
  fmt(bf, 2)
}
verbal_bf <- function(log_bf) {
  b <- exp(abs(log_bf)); favori <- if (log_bf >= 0) "H₁" else "H₀"
  force <- if (b < 3) "anecdotique" else if (b < 10) "modéré" else if (b < 30) "fort" else if (b < 100) "très fort" else "extrême"
  if (b < 1.0001) return("aucun soutien différentiel")
  paste0("soutien ", force, " en faveur de ", favori)
}
avec_graine <- function(graine, expr) {
  ancien <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (is.null(ancien)) rm(".Random.seed", envir = globalenv()) else assign(".Random.seed", ancien, envir = globalenv()))
  set.seed(graine); expr
}

# ---------- Données et résumés ----------
# Résumés : n, moyennes, écarts-types (n − 1) et corrélation
resumer <- function(x, y) list(n = length(x), mx = mean(x), my = mean(y), sx = sd(x), sy = sd(y), r = cor(x, y))
# Statistiques suffisantes et moindres carrés
statistiques <- function(rs) {
  n <- rs$n; Sxx <- (n - 1) * rs$sx^2; Syy <- (n - 1) * rs$sy^2; Sxy <- rs$r * rs$sx * rs$sy * (n - 1)
  b <- Sxy / Sxx; a <- rs$my - b * rs$mx; R2 <- rs$r^2
  c(rs, list(Sxx = Sxx, Syy = Syy, Sxy = Sxy, b = b, a = a, R2 = R2, sxb = sqrt(Sxx / n)))
}
simuler_xy <- function(n, alpha, beta, sigma, mx, sx, graine) avec_graine(graine, {
  x <- round(rnorm(n, mx, sx), 1); x <- pmax(x, 0)
  y <- round(alpha + beta * x + rnorm(n, 0, sigma), 1)
  list(x = x, y = y)
})
lire_valeurs <- function(txt) {
  v <- suppressWarnings(as.numeric(gsub(",", ".", strsplit(trimws(txt), "[[:space:];]+")[[1]], fixed = TRUE)))
  v[is.finite(v)]
}

# ---------- Moindres carrés ordinaires ----------
mco <- function(st, niveau = 0.95) {
  n <- st$n; ddl <- n - 2; sce <- st$Syy * (1 - st$R2); s <- sqrt(sce / ddl)
  se_b <- s / sqrt(st$Sxx); se_a <- s * sqrt(1 / n + st$mx^2 / st$Sxx)
  t <- st$b / se_b; p <- 2 * pt(-abs(t), ddl); q <- qt(1 - (1 - niveau) / 2, ddl)
  list(b = st$b, a = st$a, se_b = se_b, se_a = se_a, t = t, ddl = ddl, p = p, ic = st$b + c(-1, 1) * q * se_b,
    ic_a = st$a + c(-1, 1) * q * se_a, s = s, R2 = st$R2, R2aj = 1 - (1 - st$R2) * (n - 1) / ddl,
    F = t^2, beta_std = st$r)
}
# Intervalles fréquentistes de la moyenne et de prédiction en x0
mco_prediction <- function(st, x0, niveau = 0.95) {
  m <- mco(st, niveau); q <- qt(1 - (1 - niveau) / 2, m$ddl); d <- x0 - st$mx
  centre <- st$a + st$b * x0
  se_m <- m$s * sqrt(1 / st$n + d^2 / st$Sxx); se_p <- m$s * sqrt(1 + 1 / st$n + d^2 / st$Sxx)
  data.frame(x0 = x0, centre = centre, m_bas = centre - q * se_m, m_haut = centre + q * se_m, p_bas = centre - q * se_p, p_haut = centre + q * se_p)
}
diagnostics <- function(x, y) {
  m <- lm(y ~ x)
  data.frame(i = seq_along(x), x = x, y = y, ajuste = fitted(m), residu = resid(m), rstd = rstandard(m),
    levier = hatvalues(m), cook = cooks.distance(m))
}

# ---------- Facteur de Bayes ----------
log_prior_g <- function(u, n, r) { a <- n * r^2 / 2; 0.5 * log(a) - lgamma(0.5) - 1.5 * u - a / exp(u) }
# log de la vraisemblance marginale relative, pour u = log g (jacobien inclus)
lf_g <- function(u, R2, n, r) (n - 2) / 2 * log1p(exp(u)) - (n - 1) / 2 * log1p(exp(u) * (1 - R2)) + log_prior_g(u, n, r) + u
log_bf_reg <- function(R2, n, r) {
  R2 <- min(R2, 1 - 1e-12)
  um <- optimize(lf_g, c(-30, 40), maximum = TRUE, R2 = R2, n = n, r = r)$maximum; fm <- lf_g(um, R2, n, r)
  k <- c(um - 60, um - 10, um - 3, um, um + 3, um + 10, um + 60)
  aire <- sum(vapply(1:6, function(i) integrate(function(u) exp(lf_g(u, R2, n, r) - fm), k[i], k[i + 1],
    rel.tol = 1e-10, subdivisions = 500L)$value, numeric(1)))
  fm + log(aire)
}

# ---------- Ajustement bayésien ----------
# Grille de g (sur l'échelle log) pondérée par la loi a posteriori p(g | données)
grille_g <- function(R2, n, r, K = 400L) {
  R2 <- min(R2, 1 - 1e-12)
  u0 <- seq(-35, 45, by = 0.05); l0 <- lf_g(u0, R2, n, r); garde <- u0[l0 > max(l0) - 40]
  u <- seq(min(garde), max(garde), length.out = K); l <- lf_g(u, R2, n, r)
  w <- exp(l - max(l)); list(g = exp(u), w = w / sum(w))
}
Q_SIGMA <- 60L
ajuster <- function(st, r = R_DEFAUT) {
  n <- st$n; gr <- grille_g(st$R2, n, r); k <- gr$g / (1 + gr$g)
  S <- st$Syy * (1 - k * st$R2)                     # somme des carrés a posteriori pour g fixé
  pente <- list(w = gr$w, m = k * st$b, s = sqrt(k * S / ((n - 1) * st$Sxx)), df = n - 1)
  # pente standardisée theta = beta s_x / sigma : mélange de normales sur (g, quantiles de sigma)
  pq <- (seq_len(Q_SIGMA) - 0.5) / Q_SIGMA
  sig <- sqrt(outer(S / 2, 1 / qgamma(pq, (n - 1) / 2)))       # K x Q
  theta <- list(w = as.vector(gr$w %o% rep(1 / Q_SIGMA, Q_SIGMA)), m = as.vector((k * st$b * st$sxb) / sig),
    s = as.vector(matrix(sqrt(k / n), length(k), Q_SIGMA)), df = NULL)
  lbf <- log_bf_reg(st$R2, n, r); d0p <- dcauchy(0, 0, r)
  list(st = st, r = r, n = n, g = gr$g, w = gr$w, k = k, S = S, pente = pente, theta = theta, log_bf = lbf,
    dens0_prior = d0p, dens0_post = d0p / exp(lbf), sig = list(w = theta$w, v = as.vector(sig)))
}
# ---------- Mélanges (normales ou Student) ----------
mel_cdf <- function(mel, x) vapply(x, function(z) {
  zz <- (z - mel$m) / mel$s; sum(mel$w * (if (is.null(mel$df)) pnorm(zz) else pt(zz, mel$df))) }, numeric(1))
mel_dens <- function(mel, x) vapply(x, function(z) {
  zz <- (z - mel$m) / mel$s; sum(mel$w * (if (is.null(mel$df)) dnorm(zz) else dt(zz, mel$df)) / mel$s) }, numeric(1))
mel_moy <- function(mel) sum(mel$w * mel$m)
mel_quant <- function(mel, p) {
  lo <- min(mel$m - 50 * mel$s); hi <- max(mel$m + 50 * mel$s)
  vapply(p, function(q) uniroot(function(x) mel_cdf(mel, x) - q, c(lo, hi), tol = 1e-9)$root, numeric(1))
}
quant_pond <- function(v, w, p) { o <- order(v); cw <- cumsum(w[o]) / sum(w); v[o][vapply(p, function(q) which(cw >= q)[1], integer(1))] }
# Droite moyenne et prédiction en x0 : mélanges de Student sur g
mel_moyenne_x <- function(fit, x0) { st <- fit$st; d <- x0 - st$mx
  list(w = fit$w, m = st$my + fit$k * st$b * d, s = sqrt(fit$S / (st$n - 1) * (1 / st$n + fit$k * d^2 / st$Sxx)), df = st$n - 1) }
mel_prediction_x <- function(fit, x0) { st <- fit$st; d <- x0 - st$mx
  list(w = fit$w, m = st$my + fit$k * st$b * d, s = sqrt(fit$S / (st$n - 1) * (1 + 1 / st$n + fit$k * d^2 / st$Sxx)), df = st$n - 1) }
# R² a posteriori : R² = theta² / (1 + theta²)
r2_cdf <- function(fit, c) { t <- sqrt(c / (1 - c)); mel_cdf(fit$theta, t) - mel_cdf(fit$theta, -t) }
r2_quant <- function(fit, p) vapply(p, function(q) uniroot(function(c) r2_cdf(fit, c) - q, c(1e-12, 1 - 1e-9), tol = 1e-10)$root, numeric(1))

# sigma a posteriori : pour g fixé, sigma² ~ InvGamma((n − 1)/2, S/2)
sigma_cdf <- function(fit, v) vapply(v, function(t) sum(fit$w * pgamma(fit$S / (2 * t^2), (fit$n - 1) / 2, lower.tail = FALSE)), numeric(1))
sigma_quant <- function(fit, p) vapply(p, function(q) uniroot(function(v) sigma_cdf(fit, v) - q, c(1e-6, 10 * sqrt(max(fit$S))), tol = 1e-9)$root, numeric(1))
resultats <- function(fit, seuil, niveau = 0.95) {
  a <- (1 - niveau) / 2; P <- fit$pente
  p_pos <- 1 - mel_cdf(P, 0)
  list(beta = mel_moy(P), ic = mel_quant(P, c(a, 1 - a)), p_pos = p_pos, p_util = 1 - mel_cdf(P, seuil),
    p_util_neg = mel_cdf(P, -seuil), p_rope = mel_cdf(P, seuil) - mel_cdf(P, -seuil),
    theta = mel_moy(fit$theta), ic_theta = mel_quant(fit$theta, c(a, 1 - a)),
    r2 = r2_quant(fit, .5), ic_r2 = r2_quant(fit, c(a, 1 - a)),
    sigma = sigma_quant(fit, c(.5, a, 1 - a)),
    log_bf = fit$log_bf, log_bfplus = fit$log_bf + log(2 * p_pos), shrink = sum(fit$w * fit$k))
}
prob_h1 <- function(log_bf, p_h1) 1 / (1 + exp(-(log_bf + log(p_h1 / (1 - p_h1)))))
robustesse <- function(st, r_grille = seq(0.05, 1, by = 0.025))
  data.frame(r = r_grille, log_bf = vapply(r_grille, function(r) log_bf_reg(st$R2, st$n, r), numeric(1)))
# Ce que l'a priori affirme, en unités de y par unité de x
p_au_dela <- function(a, r) 1 - 2 * atan(a / r) / pi

# ---------- Simulations ----------
r_lignes <- function(x, y) {           # corrélation ligne par ligne de deux matrices
  xc <- x - rowMeans(x); yc <- y - rowMeans(y)
  rowSums(xc * yc) / sqrt(rowSums(xc^2) * rowSums(yc^2))
}
p_de_r <- function(r, n) { t <- r * sqrt((n - 2) / (1 - r^2)); 2 * pt(-abs(t), n - 2) }
tirer <- function(nb, n, beta, sigma, sx) { x <- matrix(rnorm(nb * n, 0, sx), nb); list(x = x, y = beta * x + matrix(rnorm(nb * n, 0, sigma), nb)) }
repeter_etudes <- function(nb, n, beta, sigma, sx, r, graine) avec_graine(graine, {
  d <- tirer(nb, n, beta, sigma, sx); rr <- r_lignes(d$x, d$y)
  b <- rr * apply(d$y, 1, sd) / apply(d$x, 1, sd)
  cbind(p = p_de_r(rr, n), log_bf = vapply(rr^2, log_bf_reg, numeric(1), n = n, r = r), pente = b)
})
planifier <- function(n_grille, beta, sigma, sx, r, k, nb, graine) avec_graine(graine, do.call(rbind, lapply(n_grille, function(n) {
  d1 <- tirer(nb, n, beta, sigma, sx); d0 <- tirer(nb, n, 0, sigma, sx)
  r1 <- r_lignes(d1$x, d1$y); r0 <- r_lignes(d0$x, d0$y)
  l1 <- vapply(r1^2, log_bf_reg, numeric(1), n = n, r = r); l0 <- vapply(r0^2, log_bf_reg, numeric(1), n = n, r = r)
  data.frame(n = n, h1 = mean(l1 > log(k)), h1_faux = mean(l1 < -log(k)), h0 = mean(l0 < -log(k)), h0_faux = mean(l0 > log(k)),
    puissance = mean(p_de_r(r1, n) < .05), alpha = mean(p_de_r(r0, n) < .05))
})))
suivre_etude <- function(nmax, beta, sigma, sx, r, graine, depart = 5L) avec_graine(graine, {
  x <- rnorm(nmax, 0, sx); y <- beta * x + rnorm(nmax, 0, sigma)
  do.call(rbind, lapply(depart:nmax, function(n) { rr <- cor(x[1:n], y[1:n])
    data.frame(n = n, p = p_de_r(rr, n), log_bf = log_bf_reg(rr^2, n, r), pente = rr * sd(y[1:n]) / sd(x[1:n])) }))
})
sequentiel <- function(nb, nmin, nmax, pas, beta, sigma, sx, r, k, graine) avec_graine(graine, {
  d <- tirer(nb, nmax, beta, sigma, sx); regards <- unique(c(seq(nmin, nmax, by = pas), nmax))
  rm <- matrix(vapply(regards, function(n) r_lignes(d$x[, 1:n, drop = FALSE], d$y[, 1:n, drop = FALSE]), numeric(nb)), nb)
  do.call(rbind, lapply(seq_len(nb), function(i) {
    pv <- p_de_r(rm[i, ], regards); jp <- which(pv < .05)[1]; dec <- "aucune"; nbf <- nmax
    for (j in seq_along(regards)) { lb <- log_bf_reg(rm[i, j]^2, regards[j], r)
      if (lb > log(k)) { dec <- "H1"; nbf <- regards[j]; break }
      if (lb < -log(k)) { dec <- "H0"; nbf <- regards[j]; break } }
    data.frame(p_arret = !is.na(jp), n_p = if (is.na(jp)) nmax else regards[jp], dec_bf = dec, n_bf = nbf)
  }))
})

# ---------- Scénarios ----------
# Contexte commun : x = heures d'étude par semaine, y = score à l'examen (sur 100).
NOM_X <- "Heures d’étude"; NOM_Y <- "Score"
creer <- function(titre, contexte, question, n, alpha, beta, sigma, mx, sx, graine, seuil, ajout = NULL) {
  d <- simuler_xy(n, alpha, beta, sigma, mx, sx, graine)
  if (!is.null(ajout)) { d$x <- c(d$x, ajout[1]); d$y <- c(d$y, ajout[2]) }
  list(titre = titre, contexte = contexte, question = question, x = d$x, y = d$y, seuil = seuil)
}
scenarios <- list(
  modeste = creer("Une pente prometteuse, mais de quelle ampleur ?",
    "Une conseillère pédagogique a relevé, pour 30 étudiants, le nombre d’heures d’étude par semaine et le score à l’examen final. L’équipe juge qu’une heure de plus doit rapporter au moins 1 point pour justifier une campagne d’incitation.",
    "Les étudiants qui étudient davantage réussissent-ils mieux ? Le gain par heure dépasse-t-il 1 point ?",
    30, 60, 1.2, 10, 8, 3, 2036, 1),
  nette = creer("Une pente nette",
    "Dans un second cours, 40 étudiants ont noté leurs heures d’étude. Les scores semblent suivre fidèlement l’effort fourni.",
    "Les données soutiennent-elles à la fois l’existence d’une pente et un gain de plus de 1 point par heure ?",
    40, 50, 2.5, 8, 8, 3, 2028, 1),
  nulle = creer("Aucun lien utile ?",
    "Une grande enquête auprès de 150 étudiants porte sur le temps passé à relire ses notes, une pratique dont l’efficacité est discutée.",
    "Peut-on conclure que la pente est pratiquement nulle (moins de 1 point par heure, dans un sens ou dans l’autre) ?",
    150, 70, 0, 10, 8, 3, 2027, 1),
  petit = creer("Un petit échantillon",
    "Un tuteur n’a pu interroger que 8 étudiants. La droite observée monte, mais les points sont dispersés.",
    "Que peut-on dire, et ne pas dire, avec si peu de données ?",
    8, 60, 2, 10, 8, 3, 2026, 1),
  influent = creer("Un point qui pèse lourd",
    "Sur 25 étudiants, l’un déclare 22 heures d’étude par semaine, bien plus que les autres, et obtient 98. Les 24 autres ne montrent guère de lien.",
    "Ce seul étudiant change-t-il la conclusion ? Que devient l’analyse sans lui ?",
    24, 70, 0, 10, 8, 3, 2030, 1, ajout = c(22, 98))
)
