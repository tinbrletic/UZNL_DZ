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
#   DZ3_pogreske.csv   - pogreske dN, dE, dU po epohama (bez koordinata!)
#   DZ3_statistika.csv - opisna statistika komponenata pogreske
#   DZ3_usluge.csv     - usporedba s najvecim prihvatljivim pogreskama
#   DZ3_kutijasti.png  - kutijasti dijagrami komponenata pogreske
#   DZ3_gustoca.png    - procijenjene funkcije gustoce vjerojatnosti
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

# Referentni polozaj: medijan svih rjesenja (stvarni polozaj tocke nije poznat)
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
d <- read.table(datoteka_pos, comment.char = "%", header = FALSE, stringsAsFactors = FALSE)
pos <- data.frame(
  vrijeme = as.POSIXct(paste(d[[1]], d[[2]]), format = "%Y/%m/%d %H:%M:%OS", tz = "UTC"),
  lat = d[[3]], lon = d[[4]], h = d[[5]], Q = d[[6]], ns = d[[7]]
)
pos <- pos[pos$Q %in% 1:6 & !is.na(pos$vrijeme), ]
cat(sprintf("Ucitano %d rjesenja iz %s\n", nrow(pos), datoteka_pos))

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

ref <- c(lat = median(pos$lat), lon = median(pos$lon), h = median(pos$h))
enu <- ecef2enu(geod2ecef(pos$lat, pos$lon, pos$h), ref)

pogreske <- data.frame(vrijeme_GPST = format(pos$vrijeme, "%Y-%m-%d %H:%M:%S"),
                       dN = enu[, "dN"], dE = enu[, "dE"], dU = enu[, "dU"],
                       dH = sqrt(enu[, "dN"]^2 + enu[, "dE"]^2), ns = pos$ns)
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
    P95_aps = unname(quantile(abs(x), 0.95)))
}
statistika <- as.data.frame(t(sapply(pogreske[names(komponente)], opisna)))
statistika <- cbind(komponenta = komponente, statistika)
hor <- pogreske$dH
statistika_H <- c(medijan = median(hor), P95 = unname(quantile(hor, 0.95)))
write.csv(statistika, "DZ3_statistika.csv", row.names = FALSE)
print(round(statistika[, -1], 2))

# Prikazni raspon dijagrama: 0,5. - 99,5. percentil (pojedinacna rjesenja s
# pogreskom od nekoliko km inace bi sabila dijagrame); statistika koristi sve podatke
prikaz <- function(x, L = NA) range(quantile(x, c(0.005, 0.995)), L, -L, na.rm = TRUE)

# --- Vjerojatnost prekoracenja granice (iz procijenjene funkcije gustoce) ----
p_prekoracenja_kde <- function(x, L) {
  if (is.na(L)) return(NA)
  bw <- density(x)$bw
  g <- density(x, bw = bw, from = min(x, -L) - 4 * bw, to = max(x, L) + 4 * bw, n = 2^16)
  sum(g$y[abs(g$x) > L]) * diff(g$x[1:2])
}

# --- Usporedba s uslugama ----------------------------------------------------
# zadovoljava: P95 svih komponenata <= granice; uvjetno: medijan <= granice
ocjena <- function(med, p95, L) {
  if (all(p95 <= L)) "zadovoljava" else if (all(med <= L)) "uvjetno" else "ne zadovoljava"
}
usporedba <- do.call(rbind, lapply(seq_len(nrow(usluge)), function(i) {
  u <- usluge[i, ]
  L <- c(dN = u$H95, dE = u$H95, dU = u$V95)
  p_kde <- mapply(p_prekoracenja_kde, pogreske[names(komponente)], L)
  med <- c(sapply(pogreske[names(komponente)], function(x) median(abs(x))), dH = median(hor))
  p95 <- c(statistika$P95_aps, dH = statistika_H[["P95"]])
  Lh <- c(L, dH = u$H95); ima <- !is.na(Lh)
  data.frame(oznaka = u$oznaka, usluga = u$usluga, H95 = u$H95, V95 = u$V95,
             P_kde_dN = p_kde[["dN"]], P_kde_dE = p_kde[["dE"]], P_kde_dU = p_kde[["dU"]],
             P95_dH = statistika_H[["P95"]], P95_dU = statistika["dU", "P95_aps"],
             ocjena = ocjena(med[ima], p95[ima], Lh[ima]), stringsAsFactors = FALSE)
}))
write.csv(transform(usporedba, P_kde_dN = round(P_kde_dN, 4), P_kde_dE = round(P_kde_dE, 4),
                    P_kde_dU = round(P_kde_dU, 4), P95_dH = round(P95_dH, 2),
                    P95_dU = round(P95_dU, 2)),
          "DZ3_usluge.csv", row.names = FALSE)
print(usporedba[, c("oznaka", "H95", "V95", "P95_dH", "P95_dU", "ocjena")])

# --- Grafikoni ---------------------------------------------------------------
granice <- function(k) if (k == "dU") usluge$V95 else usluge$H95
legenda_usluga <- function(k) {
  ima <- !is.na(granice(k))
  legend("topright", sprintf("%s \u00b1%g m", usluge$oznaka[ima], granice(k)[ima]),
         col = usluge$boja[ima], lty = 2, lwd = 2, bg = "white", cex = 0.85)
}

# Kutijasti dijagrami
png("DZ3_kutijasti.png", width = 2400, height = 1200, res = 300)
par(mfrow = c(1, 3), mar = c(3, 4.5, 3, 1))
for (k in names(komponente)) {
  L <- granice(k); lim <- prikaz(pogreske[[k]], L)
  boxplot(pogreske[[k]], ylim = lim, col = "grey85", outcex = 0.5, ylab = sprintf("%s [m]", k),
          main = sprintf("%s komponenta pogre\u0161ke", tools::toTitleCase(komponente[[k]])))
  abline(h = c(L, -L), col = rep(usluge$boja, 2), lty = 2, lwd = 2)
  legenda_usluga(k)
}
invisible(dev.off())

# Procijenjene funkcije gustoce vjerojatnosti (KDE, Gaussova jezgra)
png("DZ3_gustoca.png", width = 2400, height = 1200, res = 300)
par(mfrow = c(1, 3), mar = c(4.5, 4.5, 3, 1))
for (k in names(komponente)) {
  L <- granice(k); lim <- prikaz(pogreske[[k]], L)
  g <- density(pogreske[[k]], from = lim[1], to = lim[2], n = 2048)
  plot(g, xlim = lim, lwd = 2, xlab = sprintf("%s [m]  (KDE, bw = %.1f m)", k, g$bw),
       ylab = "gusto\u0107a vjerojatnosti",
       main = sprintf("%s komponenta pogre\u0161ke", tools::toTitleCase(komponente[[k]])))
  polygon(g, col = adjustcolor("grey60", 0.4), border = NA)
  abline(v = c(L, -L), col = rep(usluge$boja, 2), lty = 2, lwd = 2)
  legenda_usluga(k)
}
invisible(dev.off())

cat("Gotovo. Rezultati su spremljeni u", getwd(), "\n")
