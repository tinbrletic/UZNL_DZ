# =============================================================================
# Usluge zasnovane na lokaciji - Domaca zadaca 2 (LV4), zadatak 6.1
# Tehnicki fakultet Sveucilista u Rijeci
#
# Zadatak: Koristenjem GADM i SRTM prostornih podataka, razvijte R skriptu za
# graficki prikaz drzave i administrativne jedinice u kojima se nalaze gradovi
# Rovinj (Istarska zupanija), Osijek (Osjecko-baranjska zupanija) te London, UK.
#
# Napomena: raster::getData() iz primjera s vjezbi vise ne radi (uklonjena iz
# paketa raster). Iste baze podataka (GADM, SRTM) dohvacaju se paketom
# geodata, a obraduju paketom terra (nasljednik paketa raster).
#
# Rezultati (u radnom direktoriju):
#   DZ2_6_1_<grad>_drzava.png    - drzava (SRTM 30") s istaknutom adm. jedinicom
#   DZ2_6_1_<grad>_jedinica.png  - adm. jedinica (SRTM 3", sjencanje reljefa)
#   DZ2_6_1_pregled.png          - sve karte na jednoj slici
#   DZ2_6_1_rezultati.csv        - adm. jedinice, povrsine, nadmorske visine
# Preuzeti podaci spremaju se u poddirektorij 'podaci' (preuzimaju se samo
# pri prvom pokretanju).
# =============================================================================

rm(list = ls())

# --- Radni direktorij --------------------------------------------------------
# Alternativa, kao na vjezbama: setwd('G:\\Usluge zasnovane na lokaciji\\DZ2\\')
skripta <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
if (length(skripta) == 1) {
  setwd(dirname(normalizePath(skripta)))
} else if (!is.null(sys.frame(1)$ofile)) {
  setwd(dirname(normalizePath(sys.frame(1)$ofile)))
}

# --- Knjiznice ---------------------------------------------------------------
# install.packages(c("geodata", "terra"))
library(terra)     # vektorski i rasterski prostorni podaci
library(geodata)   # pristup bazama GADM, SRTM, WorldClim, ...

options(timeout = 600)            # SRTM datoteke su velike (desetci MB)
dir_podaci <- "podaci"
dir.create(dir_podaci, showWarnings = FALSE)

# --- Gradovi (koordinate: GeoNames, WGS84) -----------------------------------
gradovi <- data.frame(
  grad      = c("Rovinj", "Osijek", "London"),
  iso3      = c("HRV", "HRV", "GBR"),
  geonameId = c(3191518, 3193935, 2643743),
  lat       = c(45.08268, 45.55066, 51.50853),
  lon       = c(13.63457, 18.69420, -0.12574),
  stringsAsFactors = FALSE
)
tocke <- vect(gradovi, geom = c("lon", "lat"), crs = "EPSG:4326")

# --- GADM: administrativne granice -------------------------------------------
# Hrvatska: razina 1 = zupanije
# Ujedinjeno Kraljevstvo: razina 1 = England/Scotland/Wales/N. Ireland,
#                         razina 2 = grofovije i ekvivalenti (Greater London),
#                         razina 3 = gradske cetvrti (boroughs)
hr0 <- gadm("HRV", level = 0, path = dir_podaci)
hr1 <- gadm("HRV", level = 1, path = dir_podaci)
gb0 <- gadm("GBR", level = 0, path = dir_podaci)
gb1 <- gadm("GBR", level = 1, path = dir_podaci)
gb2 <- gadm("GBR", level = 2, path = dir_podaci)
gb3 <- gadm("GBR", level = 3, path = dir_podaci)

# Nedostatak u GADM 4.1: na razini 2 za Englesku nedostaju nazivi (NAME_2 = NA).
# Nazivi su prisutni u datoteci razine 3 pa se nadopunjuju preko sifre GID_2.
nazivi_2 <- unique(as.data.frame(gb3)[, c("GID_2", "NAME_2")])
nedostaje <- is.na(gb2$NAME_2)
gb2$NAME_2[nedostaje] <- nazivi_2$NAME_2[match(gb2$GID_2[nedostaje], nazivi_2$GID_2)]
cat(sprintf("GADM GBR razina 2: nadopunjeno %d od %d naziva koji nedostaju\n",
            sum(!is.na(gb2$NAME_2[nedostaje])), sum(nedostaje)))

# Za svaki grad: drzava, sloj adm. jedinica i naziv atributa s imenom jedinice
konfig <- list(
  Rovinj = list(drzava = hr0, adm = hr1, polje = "NAME_1", pod = NULL,
                naziv_drzave = "Republika Hrvatska", vrsta = "županija"),
  Osijek = list(drzava = hr0, adm = hr1, polje = "NAME_1", pod = NULL,
                naziv_drzave = "Republika Hrvatska", vrsta = "županija"),
  London = list(drzava = gb0, adm = gb2, polje = "NAME_2", pod = gb3,
                naziv_drzave = "Ujedinjeno Kraljevstvo", vrsta = "")
)

# GADM nazive zapisuje bez dijakritickih znakova; za naslove karata
# koriste se sluzbeni hrvatski nazivi
nazivi_prikaz <- c("Istarska" = "Istarska županija",
                   "Osjecko-Baranjska" = "Osječko-baranjska županija")
naziv_za_prikaz <- function(n) ifelse(n %in% names(nazivi_prikaz), nazivi_prikaz[n], n)

# --- SRTM: digitalni elevacijski model ---------------------------------------
# elevation_30s: SRTM agregiran na 30" (~1 km), izrezan po granici drzave
#                (isti skup podataka kao raster::getData('alt') s vjezbi)
# elevation_3s : izvorne SRTM v4.1 plocice 5° x 5° rezolucije 3" (~90 m)
dem_drzava <- list(
  HRV = elevation_30s(country = "HRV", path = dir_podaci),
  GBR = elevation_30s(country = "GBR", path = dir_podaci)
)

# Dohvat i spajanje svih SRTM 3" plocica koje pokrivaju zadani obuhvat
srtm_3s <- function(obuhvat) {
  e <- as.vector(ext(obuhvat))
  sred_lon <- seq(floor(e["xmin"] / 5) * 5, floor(e["xmax"] / 5) * 5, by = 5) + 2.5
  sred_lat <- seq(floor(e["ymin"] / 5) * 5, floor(e["ymax"] / 5) * 5, by = 5) + 2.5
  plocice <- list()
  for (lo in sred_lon) for (la in sred_lat) {
    plocice[[length(plocice) + 1]] <- elevation_3s(lon = lo, lat = la, path = dir_podaci)
  }
  dem <- if (length(plocice) == 1) plocice[[1]] else merge(sprc(plocice))
  crop(dem, ext(obuhvat) + 0.05)
}

# --- Analiza: u kojoj se adm. jedinici nalazi grad (tocka u poligonu) -------
paleta <- map.pal("elevation", 100)
rezultati <- list()

for (g in gradovi$grad) {
  k <- konfig[[g]]
  t <- tocke[tocke$grad == g]
  presjek <- extract(k$adm, t)
  k$naziv <- presjek[[k$polje]][1]
  k$jedinica <- k$adm[k$adm[[k$polje]] == k$naziv]
  k$tocka <- t
  k$dem3 <- srtm_3s(k$jedinica)
  dem_jed <- mask(crop(k$dem3, k$jedinica), k$jedinica)
  if (!is.null(k$pod)) k$naziv_pod <- extract(k$pod, t)$NAME_3[1]

  rezultati[[g]] <- data.frame(
    grad = g, drzava = k$naziv_drzave,
    adm_jedinica = k$naziv,
    gradska_cetvrt = if (is.null(k$naziv_pod)) NA else k$naziv_pod,
    lat = gradovi$lat[gradovi$grad == g], lon = gradovi$lon[gradovi$grad == g],
    povrsina_km2 = round(expanse(k$jedinica, unit = "km"), 1),
    visina_grada_m = extract(k$dem3, t)[1, 2],
    min_visina_m = global(dem_jed, "min", na.rm = TRUE)[1, 1],
    sr_visina_m = round(global(dem_jed, "mean", na.rm = TRUE)[1, 1], 1),
    max_visina_m = global(dem_jed, "max", na.rm = TRUE)[1, 1]
  )
  konfig[[g]] <- k
}
rezultati <- do.call(rbind, rezultati)
rownames(rezultati) <- NULL
print(rezultati)
write.csv(rezultati, "DZ2_6_1_rezultati.csv", row.names = FALSE, fileEncoding = "UTF-8")

# --- Graficki prikaz ---------------------------------------------------------
oznaci_grad <- function(t, naziv, cex = 1) {
  points(t, pch = 21, bg = "yellow", col = "black", cex = 1.6 * cex, lwd = 1.5)
  text(t, labels = naziv, pos = 4, font = 2, cex = 0.95 * cex, halo = TRUE)
}

# (a) drzava: SRTM 30", granice adm. jedinica, istaknuta jedinica i grad
karta_drzave <- function(k, g, cex = 1) {
  dem <- dem_drzava[[gradovi$iso3[gradovi$grad == g]]]
  plot(dem, col = paleta, background = "#d6eaf8", mar = c(4, 4, 3.5, 7),
       main = sprintf("%s - %s", k$naziv_drzave, g),
       plg = list(title = "visina\n[m n.v.]", cex = 0.8 * cex),
       xlab = "geografska dužina [°]", ylab = "geografska širina [°]",
       cex.main = cex)
  if (g == "London") lines(gb1, col = "grey15", lwd = 1.2)
  lines(k$adm, col = "grey30", lwd = 0.5)
  lines(k$drzava, col = "black", lwd = 1)
  lines(k$jedinica, col = "red", lwd = 2.5)
  oznaci_grad(k$tocka, g, cex)
  # legenda u kutu karte koji pada na more (HR: jugozapad, UK: sjeverozapad)
  e <- ext(dem)
  dolje <- g != "London"
  legend(xmin(e), if (dolje) ymin(e) else ymax(e), xjust = 0, yjust = if (dolje) 0 else 1,
         bg = "white", cex = 0.8 * cex,
         legend = c(naziv_za_prikaz(k$naziv), "granice adm. jedinica (GADM)", g),
         col = c("red", "grey30", "black"), lwd = c(2.5, 0.8, NA),
         pch = c(NA, NA, 21), pt.bg = c(NA, NA, "yellow"), pt.cex = 1.4)
}

# (b) adm. jedinica: SRTM 3" + sjencanje reljefa; okolica je prigusena
karta_jedinice <- function(k, g, cex = 1) {
  dem <- crop(k$dem3, ext(k$jedinica) + 0.03)
  nagib  <- terrain(dem, "slope", unit = "radians")
  azimut <- terrain(dem, "aspect", unit = "radians")
  sjena  <- shade(nagib, azimut, angle = 40, direction = 315)
  okolica <- erase(as.polygons(ext(dem), crs = crs(dem)), k$jedinica)

  plot(dem, col = paleta, background = "#d6eaf8", mar = c(4, 4, 3.5, 7),
       main = sprintf("%s (%s)", naziv_za_prikaz(k$naziv), g),
       plg = list(title = "visina\n[m n.v.]", cex = 0.8 * cex),
       xlab = "geografska dužina [°]", ylab = "geografska širina [°]",
       cex.main = cex)
  plot(sjena, col = grey(0:100 / 100, alpha = 0.35), legend = FALSE, add = TRUE)
  polys(okolica, col = rgb(1, 1, 1, 0.6), border = NA)
  if (!is.null(k$pod)) lines(crop(k$pod, k$jedinica), col = "grey25", lwd = 0.6)
  lines(k$adm, col = "grey40", lwd = 0.8)
  lines(k$jedinica, col = "red", lwd = 2.5)
  oznaci_grad(k$tocka, g, cex)
  text(xmax(dem), ymin(dem), "SRTM 3\" (~90 m), GADM 4.1", adj = c(1.03, -0.6),
       cex = 0.65 * cex, col = "grey20")
}

for (g in gradovi$grad) {
  k <- konfig[[g]]
  png(sprintf("DZ2_6_1_%s_drzava.png", g), width = 2000, height = 1700, res = 220)
  karta_drzave(k, g)
  dev.off()
  png(sprintf("DZ2_6_1_%s_jedinica.png", g), width = 2000, height = 1700, res = 220)
  karta_jedinice(k, g)
  dev.off()
}

png("DZ2_6_1_pregled.png", width = 2600, height = 3300, res = 220)
par(mfrow = c(3, 2))
for (g in gradovi$grad) {
  karta_drzave(konfig[[g]], g, cex = 0.85)
  karta_jedinice(konfig[[g]], g, cex = 0.85)
}
dev.off()

cat("\nGotovo. Slike i tablica rezultata spremljene su u:", getwd(), "\n")
