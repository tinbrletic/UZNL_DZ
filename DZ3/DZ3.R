# =============================================================================
# Usluge zasnovane na lokaciji - Domaca zadaca 3 (LV7)
# Tehnicki fakultet Sveucilista u Rijeci
#
# Zadatak: Opisna statisticka analiza komponenata pogreske odredivanja polozaja
# (sjeverne, istocne i nadmorske visine) satelitskim sustavom GPS te procjena
# primjenjivosti GNSS PNT usluge za tri usluge iz knjiznice EUSPA User Needs
# and Requirements.
#
# Ulaz (u radnom direktoriju):
#   *.pos - rjesenje alata RTKPOST (RTKLIB), nacin rada Single (SPP),
#           format Lat/Lon/Height, vidi DZ3_rtkpost.conf
#
# Rezultati (u radnom direktoriju):
#   DZ3_pogreske.csv      - pogreske dN, dE, dU po epohama (bez koordinata!)
#   DZ3_statistika.csv    - opisna statistika komponenata pogreske
#   DZ3_usluge.csv        - usporedba s najvecim prihvatljivim pogreskama
#   DZ3_kutijasti.png     - kutijasti dijagrami komponenata pogreske
#   DZ3_gustoca.png       - procijenjene funkcije gustoce vjerojatnosti
#   DZ3_vremenski_niz.png - pogreske i broj satelita kroz vrijeme
#   DZ3_horizontalno.png  - horizontalna pogreska (dE, dN) i granice usluga
#
# Napomena o privatnosti (LV7): datoteka DZ3_pogreske.csv sadrzi samo
# pogreske, a ne stvarni polozaj prijamnika.
# =============================================================================

rm(list = setdiff(ls(), c("dz3_pos", "params")))   # dz3_pos, params: iz DZ3_izvjestaj.Rmd

# --- Radni direktorij --------------------------------------------------------
# Alternativa, kao na vjezbama: setwd('G:\\Usluge zasnovane na lokaciji\\DZ3\\')
skripta <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
if (length(skripta) == 1) {
  setwd(dirname(normalizePath(skripta)))
} else if (!is.null(sys.frame(1)$ofile)) {
  setwd(dirname(normalizePath(sys.frame(1)$ofile)))
}

# --- Postavke ----------------------------------------------------------------
# Datoteka s rjesenjem RTKPOST-a; ako nije zadana, uzima se jedina *.pos datoteka
datoteka_pos <- if (exists("dz3_pos")) dz3_pos else list.files(".", "\\.pos$")[1]
if (is.na(datoteka_pos)) stop("U radnom direktoriju nema datoteke *.pos (RTKPOST)")
if (length(list.files(".", "\\.pos$")) > 1 && !exists("dz3_pos"))
  warning("Vise .pos datoteka u direktoriju; koristi se ", datoteka_pos)

# Referentni (stvarni) polozaj:
#   "median" - medijan svih rjesenja (stvarni polozaj nije poznat; pogreske tada
#              opisuju rasipanje oko srednjeg polozaja, a ne sustavni pomak)
#   "poznat" - poznate koordinate tocke (WGS84/ETRS89, ELIPSOIDNA visina)
referenca <- "median"
ref_poznat <- c(lat = NA, lon = NA, h = NA)   # [deg, deg, m]

# Najvece prihvatljive pogreske (95 %) za izabrane usluge (EUSPA UNR).
# Horizontalna granica primjenjuje se na sjevernu i istocnu komponentu (kao na
# vjezbama) te na ukupnu horizontalnu pogresku; NA = nema zahtjeva.
usluge <- data.frame(
  oznaka = c("U1", "U2", "U3"),
  usluga = c("Pomorstvo: obalna plovidba i prilaz luci",
             "Cestovni promet: eCall",
             "Zrakoplovstvo: prilaz LPV-200"),
  izvor  = c("EUSPA Maritime and Inland Waterways UNR; IMO A.1046(27)",
             "EUSPA Road UNR; Delegirana uredba (EU) 2017/79",
             "EUSPA Aviation and Drones UNR; ICAO Annex 10"),
  H95 = c(10, 15, 16),
  V95 = c(NA, NA, 4),
  boja = c("#1f77b4", "#d62728", "#2ca02c"),
  stringsAsFactors = FALSE
)

# --- Ucitavanje rjesenja RTKPOST ---------------------------------------------
# Format (Lat/Lon/Height): datum vrijeme lat lon visina Q ns sdn sde sdu ...
procitaj_pos <- function(datoteka) {
  zaglavlje <- grep("^%", readLines(datoteka, n = 100), value = TRUE)
  if (!any(grepl("latitude\\(deg\\)", zaglavlje)))
    stop("Neocekivan format .pos datoteke; u RTKPOST-u odabrati Lat/Lon/Height ",
         "u stupnjevima (ddd.ddd), vidi DZ3_rtkpost.conf")
  d <- read.table(datoteka, comment.char = "%", header = FALSE,
                  stringsAsFactors = FALSE)
  p <- data.frame(
    vrijeme = as.POSIXct(paste(d[[1]], d[[2]]), format = "%Y/%m/%d %H:%M:%OS",
                         tz = "UTC"),
    lat = d[[3]], lon = d[[4]], h = d[[5]], Q = d[[6]], ns = d[[7]]
  )
  if (all(is.na(p$vrijeme)))
    stop("Vrijeme u .pos datoteci nije oblika yyyy/mm/dd hh:mm:ss ",
         "(RTKPOST: Time Format = hh:mm:ss GPST), vidi DZ3_rtkpost.conf")
  p
}
pos <- procitaj_pos(datoteka_pos)
pos <- pos[pos$Q %in% 1:6 & !is.na(pos$vrijeme), ]
cat(sprintf("Ucitano %d rjesenja iz %s (%s - %s GPST)\n", nrow(pos), datoteka_pos,
            format(min(pos$vrijeme), "%Y-%m-%d %H:%M:%S"),
            format(max(pos$vrijeme), "%H:%M:%S")))

# --- Pretvorba u lokalni koordinatni sustav ENU ------------------------------
# Geodetske koordinate (WGS84) -> ECEF -> sjever/istok/gore oko referentne tocke
geod2ecef <- function(lat, lon, h) {
  a <- 6378137; f <- 1 / 298.257223563; e2 <- f * (2 - f)
  fi <- lat * pi / 180; la <- lon * pi / 180
  N <- a / sqrt(1 - e2 * sin(fi)^2)
  cbind(x = (N + h) * cos(fi) * cos(la),
        y = (N + h) * cos(fi) * sin(la),
        z = (N * (1 - e2) + h) * sin(fi))
}
ecef2enu <- function(xyz, ref) {
  fi <- ref[["lat"]] * pi / 180; la <- ref[["lon"]] * pi / 180
  d <- sweep(xyz, 2, geod2ecef(ref[["lat"]], ref[["lon"]], ref[["h"]]))
  cbind(dE = -sin(la) * d[, 1] + cos(la) * d[, 2],
        dN = -sin(fi) * cos(la) * d[, 1] - sin(fi) * sin(la) * d[, 2] + cos(fi) * d[, 3],
        dU =  cos(fi) * cos(la) * d[, 1] + cos(fi) * sin(la) * d[, 2] + sin(fi) * d[, 3])
}

ref <- if (referenca == "poznat") ref_poznat else
  c(lat = median(pos$lat), lon = median(pos$lon), h = median(pos$h))
if (anyNA(ref)) stop("Referentni polozaj nije zadan (ref_poznat)")
enu <- ecef2enu(geod2ecef(pos$lat, pos$lon, pos$h), ref)

pogreske <- data.frame(vrijeme_GPST = format(pos$vrijeme, "%Y-%m-%d %H:%M:%S"),
                       dN = enu[, "dN"], dE = enu[, "dE"], dU = enu[, "dU"],
                       dH = sqrt(enu[, "dN"]^2 + enu[, "dE"]^2),
                       Q = pos$Q, ns = pos$ns)
write.csv(transform(pogreske, dN = round(dN, 3), dE = round(dE, 3),
                    dU = round(dU, 3), dH = round(dH, 3)),
          "DZ3_pogreske.csv", row.names = FALSE)

# --- Opisna statistika -------------------------------------------------------
komponente <- c(dN = "sjeverna", dE = "isto\u010dna", dU = "visinska")
opisna <- function(x) {
  b <- boxplot.stats(x)
  c(n = length(x), sredina = mean(x), sd = sd(x), min = min(x),
    Q1 = unname(quantile(x, 0.25)), medijan = median(x),
    Q3 = unname(quantile(x, 0.75)), max = max(x), IQR = IQR(x),
    brk_donji = b$stats[1], brk_gornji = b$stats[5], izdvojenice = length(b$out),
    RMS = sqrt(mean(x^2)), P95_aps = unname(quantile(abs(x), 0.95)))
}
statistika <- as.data.frame(t(sapply(pogreske[names(komponente)], opisna)))
statistika <- cbind(komponenta = komponente, statistika)
hor <- pogreske$dH
statistika_H <- c(medijan = median(hor), RMS = sqrt(mean(hor^2)),
                  CEP50 = unname(quantile(hor, 0.5)), P95 = unname(quantile(hor, 0.95)))
write.csv(statistika, "DZ3_statistika.csv", row.names = FALSE)
print(round(statistika[, -1], 2))

# --- Vjerojatnost prekoracenja granice ---------------------------------------
# Iz procijenjene funkcije gustoce (KDE, Gaussova jezgra) i empirijski
gustoca <- lapply(pogreske[names(komponente)], density)
p_prekoracenja_kde <- function(x, L) {
  if (is.na(L)) return(NA)
  bw <- density(x)$bw
  g <- density(x, bw = bw, from = min(x, -L) - 4 * bw, to = max(x, L) + 4 * bw,
               n = 8192)
  izvan <- abs(g$x) > L
  sum(g$y[izvan]) * diff(g$x[1:2])
}
p_prekoracenja_emp <- function(x, L) if (is.na(L)) NA else mean(abs(x) > L)

# --- Usporedba s uslugama ----------------------------------------------------
ocjena <- function(med, p95, L) {
  if (all(p95 <= L, na.rm = TRUE)) "zadovoljava"
  else if (all(med <= L, na.rm = TRUE)) "uvjetno"
  else "ne zadovoljava"
}
usporedba <- do.call(rbind, lapply(seq_len(nrow(usluge)), function(i) {
  u <- usluge[i, ]
  L <- c(dN = u$H95, dE = u$H95, dU = u$V95)
  p_kde <- mapply(p_prekoracenja_kde, pogreske[names(komponente)], L)
  p_emp <- mapply(p_prekoracenja_emp, pogreske[names(komponente)], L)
  med <- c(sapply(pogreske[names(komponente)], function(x) median(abs(x))), dH = median(hor))
  p95 <- c(statistika$P95_aps, dH = statistika_H[["P95"]])
  Lh <- c(L, dH = u$H95)
  data.frame(oznaka = u$oznaka, usluga = u$usluga, H95 = u$H95, V95 = u$V95,
             P_kde_dN = p_kde[["dN"]], P_kde_dE = p_kde[["dE"]], P_kde_dU = p_kde[["dU"]],
             P_emp_dH = mean(hor > u$H95),
             P95_dH = statistika_H[["P95"]], P95_dU = statistika["dU", "P95_aps"],
             ocjena = ocjena(med[!is.na(Lh)], p95[!is.na(Lh)], Lh[!is.na(Lh)]),
             stringsAsFactors = FALSE)
}))
write.csv(transform(usporedba, P_kde_dN = round(P_kde_dN, 4), P_kde_dE = round(P_kde_dE, 4),
                    P_kde_dU = round(P_kde_dU, 4), P_emp_dH = round(P_emp_dH, 4),
                    P95_dH = round(P95_dH, 2), P95_dU = round(P95_dU, 2)),
          "DZ3_usluge.csv", row.names = FALSE)
print(usporedba[, c("oznaka", "H95", "V95", "P95_dH", "P95_dU", "ocjena")])

# --- Grafikoni ---------------------------------------------------------------
granice <- function(k) if (k == "dU") usluge$V95 else usluge$H95
legenda_usluga <- function(k, poz = "topright") {
  ima <- !is.na(granice(k))
  if (any(ima)) legend(poz, sprintf("%s \u00b1%g m", usluge$oznaka[ima], granice(k)[ima]),
                       col = usluge$boja[ima], lty = 2, lwd = 2, bg = "white", cex = 0.85)
}

# Kutijasti dijagrami
png("DZ3_kutijasti.png", width = 2400, height = 1200, res = 200)
par(mfrow = c(1, 3), mar = c(3, 4.5, 3, 1))
for (k in names(komponente)) {
  L <- granice(k)
  lim <- range(pogreske[[k]], L, -L, na.rm = TRUE)
  boxplot(pogreske[[k]], ylim = lim, col = "grey85", outcex = 0.5,
          ylab = sprintf("%s [m]", k),
          main = sprintf("%s komponenta pogre\u0161ke", tools::toTitleCase(komponente[[k]])))
  abline(h = c(L, -L), col = rep(usluge$boja, 2), lty = 2, lwd = 2)
  legenda_usluga(k)
}
invisible(dev.off())

# Procijenjene funkcije gustoce vjerojatnosti
png("DZ3_gustoca.png", width = 2400, height = 1200, res = 200)
par(mfrow = c(1, 3), mar = c(4.5, 4.5, 3, 1))
for (k in names(komponente)) {
  L <- granice(k); g <- gustoca[[k]]
  xlim <- range(g$x, L, -L, na.rm = TRUE)
  plot(g, xlim = xlim, lwd = 2, xlab = sprintf("%s [m]", k), ylab = "gusto\u0107a vjerojatnosti",
       main = sprintf("%s komponenta (KDE, bw = %.2f m)",
                      tools::toTitleCase(komponente[[k]]), g$bw))
  polygon(g, col = adjustcolor("grey60", 0.4), border = NA)
  rug(quantile(pogreske[[k]], c(0.25, 0.5, 0.75)), lwd = 2)
  abline(v = c(L, -L), col = rep(usluge$boja, 2), lty = 2, lwd = 2)
  legenda_usluga(k)
}
invisible(dev.off())

# Vremenski niz pogresaka i broj satelita
png("DZ3_vremenski_niz.png", width = 2400, height = 1600, res = 200)
par(mfrow = c(4, 1), mar = c(2, 4.5, 1, 1), oma = c(2, 0, 0, 0))
t <- pos$vrijeme
for (k in names(komponente)) {
  plot(t, pogreske[[k]], type = "l", col = "grey30", ylab = sprintf("%s [m]", k), xlab = "")
  abline(h = 0, col = "grey60")
}
plot(t, pos$ns, type = "s", col = "darkorange", ylab = "broj satelita", xlab = "")
mtext("vrijeme (GPST)", side = 1, outer = TRUE, line = 0.5)
invisible(dev.off())

# Horizontalna pogreska s granicama usluga
png("DZ3_horizontalno.png", width = 1600, height = 1600, res = 200)
par(mar = c(4.5, 4.5, 3, 1))
r <- max(c(hor, usluge$H95))
plot(pogreske$dE, pogreske$dN, asp = 1, pch = 16, cex = 0.3,
     col = adjustcolor("grey20", 0.3), xlim = c(-r, r), ylim = c(-r, r),
     xlab = "dE [m]", ylab = "dN [m]", main = "Horizontalna pogre\u0161ka polo\u017eaja")
kut <- seq(0, 2 * pi, length.out = 361)
for (i in seq_len(nrow(usluge)))
  lines(usluge$H95[i] * cos(kut), usluge$H95[i] * sin(kut), col = usluge$boja[i], lty = 2, lwd = 2)
lines(statistika_H[["P95"]] * cos(kut), statistika_H[["P95"]] * sin(kut), lwd = 2)
abline(h = 0, v = 0, col = "grey60")
legend("topright", c(sprintf("%s %g m", usluge$oznaka, usluge$H95),
                     sprintf("P95 = %.1f m", statistika_H[["P95"]])),
       col = c(usluge$boja, "black"), lty = c(2, 2, 2, 1), lwd = 2, bty = "o",
       bg = "white", cex = 0.85)
invisible(dev.off())

cat("Gotovo. Rezultati su spremljeni u", getwd(), "\n")
