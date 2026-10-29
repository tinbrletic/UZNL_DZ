# =============================================================================
# Usluge zasnovane na lokaciji - Domaca zadaca 1 (LV2)
# Tehnicki fakultet Sveucilista u Rijeci
#
# Zadatak: Napisati skriptu u R-u koja ce graficki prikazati kartu Republike
# Hrvatske i na njoj oznaciti tri mjesta koja najvise volite posjetiti.
# Koristiti knjiznicu rworldmap. Geografske koordinate mjesta potraziti na
# stranici http://www.geonames.org.
#
# Rezultati (u radnom direktoriju):
#   DZ1_karta_Hrvatske.png / .jpg   - karta RH s tri oznacena mjesta
#   DZ1_Hrvatska_u_Europi.png       - polozaj RH u Europi
#   DZ1_mjesta.csv                  - koordinate mjesta (GeoNames)
#   DZ1_udaljenosti.csv             - medusobne udaljenosti mjesta [km]
# =============================================================================

rm(list = ls())

# --- Radni direktorij --------------------------------------------------------
# Rezultati se spremaju u direktorij u kojem se nalazi skripta
# (radi i kod Rscript poziva i kod source() u RStudiju).
# Alternativa, kao na vjezbama: setwd('G:\\Usluge zasnovane na lokaciji\\DZ1\\')
skripta <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
if (length(skripta) == 1) {
  setwd(dirname(normalizePath(skripta)))
} else if (!is.null(sys.frame(1)$ofile)) {
  setwd(dirname(normalizePath(sys.frame(1)$ofile)))
}

# --- Knjiznice ---------------------------------------------------------------
# install.packages(c("rworldmap", "rworldxtra", "sp"))
library(rworldmap)   # digitalna karta svijeta (granice drzava)
library(sp)          # prostorni objekti, udaljenosti na elipsoidu

# rworldxtra sadrzi kartu visoke rezolucije; bez nje koristi se "low"
rezolucija <- if (requireNamespace("rworldxtra", quietly = TRUE)) "high" else "low"
svijet <- getMap(resolution = rezolucija)
hrvatska <- svijet[which(svijet$ISO3 == "HRV"), ]

# --- Tri mjesta koja najvise volim posjetiti --------------------------------
# Koordinate (WGS84, decimalni stupnjevi) preuzete s GeoNames
# (https://www.geonames.org, skup podataka HR.txt); geonameId omogucuje
# provjeru: https://www.geonames.org/<geonameId>
mjesta <- data.frame(
  naziv     = c("Dubrovnik", "Hvar", "NP Plitvička jezera"),
  geonameId = c(3201047, 3199180, 3193170),
  lat       = c(42.64125, 43.17250, 44.85000),
  lon       = c(18.10909, 16.44278, 15.61667),
  stringsAsFactors = FALSE
)
write.csv(mjesta, "DZ1_mjesta.csv", row.names = FALSE, fileEncoding = "UTF-8")
print(mjesta)

# --- Pomocne funkcije -------------------------------------------------------
# Oznake koordinatnih osi u stupnjevima (npr. 15°E, 20°W, 44°N) i mreza
# meridijana/paralela s razmakom 'korak' stupnjeva
osi_u_stupnjevima <- function(korak = 1) {
  usr <- par("usr")
  xs <- seq(ceiling(usr[1] / korak) * korak, floor(usr[2] / korak) * korak, by = korak)
  ys <- seq(ceiling(usr[3] / korak) * korak, floor(usr[4] / korak) * korak, by = korak)
  axis(1, at = xs, labels = ifelse(xs < 0, paste0(-xs, "°W"), paste0(xs, "°E")),
       cex.axis = 0.8)
  axis(2, at = ys, labels = paste0(ys, "°N"), cex.axis = 0.8, las = 1)
  abline(v = xs, h = ys, col = adjustcolor("grey40", 0.25), lty = 3)
  box()
}

# Omjer osi za kartu u geografskim koordinatama: 1° geografske duzine je
# na sirini phi kraci od 1° geografske sirine za faktor cos(phi)
omjer_osi <- function(ylim) 1 / cos(mean(ylim) * pi / 180)

# --- Karta Republike Hrvatske ------------------------------------------------
nacrtaj_kartu_hr <- function() {
  xlim <- c(13.2, 19.6)
  ylim <- c(42.2, 46.7)
  boja_mora   <- "#d6eaf8"
  boja_kopna  <- "#eeeeee"
  boja_hr     <- "#f9e79f"
  boje_mjesta <- c("#c0392b", "#2471a3", "#1e8449")

  par(mar = c(4, 4.5, 3.5, 1), bg = "white")
  plot(svijet, xlim = xlim, ylim = ylim, asp = omjer_osi(ylim),
       col = boja_kopna, border = "grey60", bg = boja_mora)
  plot(hrvatska, col = boja_hr, border = "grey20", lwd = 1.5, add = TRUE)
  osi_u_stupnjevima(korak = 1)

  # Nazivi susjednih drzava
  text(c(14.6, 17.3, 19.6, 17.6, 19.25, 13.6),
       c(46.35, 46.45, 44.6, 44.3, 43.1, 45.9),
       c("SLOVENIJA", "MAĐARSKA", "SRBIJA", "BOSNA I\nHERCEGOVINA",
         "CRNA GORA", "ITALIJA"),
       col = "grey35", cex = 0.7, font = 3)
  text(15.0, 43.3, "Jadransko more", col = "#2e86c1", cex = 0.85, font = 3, srt = -35)
  text(16.2, 45.5, "REPUBLIKA\nHRVATSKA", col = "grey15", cex = 0.95, font = 2)

  # Tri omiljena mjesta
  points(mjesta$lon, mjesta$lat, pch = 21, bg = boje_mjesta, col = "black",
         cex = 2.2, lwd = 1.5)
  text(mjesta$lon, mjesta$lat, labels = seq_len(nrow(mjesta)),
       col = "white", font = 2, cex = 0.75)
  text(mjesta$lon, mjesta$lat, labels = mjesta$naziv, pos = c(4, 1, 4),
       offset = 0.9, font = 2, cex = 0.9)

  legend("bottomleft", bg = "white", cex = 0.78, pt.cex = 1.6,
         title = "Omiljena mjesta (GeoNames, WGS84)",
         legend = sprintf("%d. %s  (%.4f°N, %.4f°E)", seq_len(nrow(mjesta)),
                          mjesta$naziv, mjesta$lat, mjesta$lon),
         pch = 21, pt.bg = boje_mjesta, col = "black")
  title(main = "Republika Hrvatska - tri mjesta koja najviše volim posjetiti",
        xlab = "geografska dužina [°]", ylab = "geografska širina [°]")
  usr <- par("usr")
  text(usr[2], usr[3], adj = c(1.02, -0.6), cex = 0.62, col = "grey30",
       sprintf("Karta: rworldmap (rezolucija '%s'), koordinate: geonames.org", rezolucija))
}

png("DZ1_karta_Hrvatske.png", width = 2000, height = 1700, res = 220)
nacrtaj_kartu_hr()
dev.off()

jpeg("DZ1_karta_Hrvatske.jpg", width = 2000, height = 1700, res = 220, quality = 95)
nacrtaj_kartu_hr()
dev.off()

nacrtaj_kartu_hr()   # prikaz i u interaktivnom grafickom prozoru

# --- Polozaj Hrvatske u Europi (kao primjer s vjezbi) -----------------------
europa <- getMap(resolution = "low")
png("DZ1_Hrvatska_u_Europi.png", width = 1800, height = 1700, res = 220)
xlim <- c(-20, 45); ylim <- c(35, 71)
par(mar = c(4, 4.5, 3.5, 1))
plot(europa, xlim = xlim, ylim = ylim, asp = omjer_osi(ylim),
     col = "#eeeeee", border = "grey60", bg = "#d6eaf8")
plot(europa[which(europa$ISO3 == "HRV"), ], col = "#e74c3c", border = "grey20", add = TRUE)
points(mjesta$lon, mjesta$lat, pch = 19, cex = 0.5)
osi_u_stupnjevima(korak = 10)
title(main = "Položaj Republike Hrvatske u Europi",
      xlab = "geografska dužina [°]", ylab = "geografska širina [°]")
dev.off()

# --- Medusobne udaljenosti mjesta (ortodroma na elipsoidu WGS84) ------------
udaljenosti <- spDists(as.matrix(mjesta[, c("lon", "lat")]), longlat = TRUE)
dimnames(udaljenosti) <- list(mjesta$naziv, mjesta$naziv)
udaljenosti <- round(udaljenosti, 1)
write.csv(udaljenosti, "DZ1_udaljenosti.csv", fileEncoding = "UTF-8")
cat("\nMedusobne udaljenosti mjesta [km]:\n")
print(udaljenosti)
