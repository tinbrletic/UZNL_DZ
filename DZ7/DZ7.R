# =============================================================================
# Usluge zasnovane na lokaciji - Domaca zadaca 7 (LV19)
# Tehnicki fakultet Sveucilista u Rijeci
#
# Zadatak: S internetske stranice DHMZ preuzeti opazanja temperature mora u
# 13:00 sati za dan po izboru, odrediti koordinate polozaja mjernih mjesta
# pomocu OSM Nominatim, ucitati strukturirane podatke u R, kreirati rastersku
# mrezu od 80 000 tocaka u obalnom podrucju RH, razviti prostorni prognosticki
# model postupkom kriginga te graficki prikazati prognozirane vrijednosti,
# prostornu varijancu i 95 %-tno podrucje pouzdanosti.
#
# Podaci:
#  - DHMZ, "Temperatura mora" (meteo.hr/podaci.php?section=podaci_vrijeme&param=more_n).
#    Stranica prikazuje samo tekuci dan, pa se za odabrani dan (10. 12. 2026.)
#    koristi kopija iste stranice u arhivi Internet Archive (web.archive.org),
#    snimljena 10. 12. 2026. u 18:00 CET (sva mjerenja tog dana su objavljena);
#  - koordinate mjernih mjesta: OSM Nominatim (najvise 1 upit u sekundi,
#    zaglavlje User-Agent; odgovori se spremaju u 'podaci/nominatim');
#  - obris kopna (podrucje modela i karta): GADM 4.1, knjiznica geodata.
#
# Rezultati (u radnom direktoriju):
#   DZ7_postaje.csv - strukturirani podaci: postaje, koordinate, T mora u 13 h
#   DZ7_model.csv   - usporedba modela unakrsnom validacijom (leave-one-out)
#   DZ7_kriging.png - prognoza, varijanca, 95 % podrucje pouzdanosti, variogram
# =============================================================================

rm(list = ls())

# --- Radni direktorij --------------------------------------------------------
# Alternativa, kao na vjezbama: setwd('G:\\Usluge zasnovane na lokaciji\\DZ7\\')
skripta <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
if (length(skripta) == 1) {
  setwd(dirname(normalizePath(skripta)))
} else if (!is.null(sys.frame(1)$ofile)) {
  setwd(dirname(normalizePath(sys.frame(1)$ofile)))
}

# --- Knjiznice ---------------------------------------------------------------
# install.packages(c("sf", "terra", "gstat", "httr", "jsonlite", "rvest", "geodata"))
suppressPackageStartupMessages({
  library(sf)         # vektorski podaci, projekcija HTRS96/TM
  library(terra)      # rasterska mreza
  library(gstat)      # variogram, krige(), krige.cv()
  library(httr)       # HTTP upiti (DHMZ, Nominatim)
  library(jsonlite)   # odgovori usluge Nominatim
  library(rvest)      # tablica s internetske stranice DHMZ
})
if (!interactive()) pdf(NULL)   # bez datoteke Rplots.pdf kod Rscript poziva

UA <- user_agent("RiTeh-LBS-DZ7/1.0 (studentska domaca zadaca, R httr)")
dir.create(file.path("podaci", "nominatim"), recursive = TRUE, showWarnings = FALSE)
HTRS <- 3765                    # HTRS96/TM (EPSG:3765), koordinate u metrima

# =============================================================================
# A) STRUKTURIRANJE PODATAKA: DHMZ (T mora u 13 h) + OSM Nominatim -> CSV
# =============================================================================

# --- A1) Temperatura mora, DHMZ, 10. 12. 2026. --------------------------------
datum  <- "10.12.2026"
termin <- "13"
url_dhmz   <- "https://meteo.hr/podaci.php?section=podaci_vrijeme&param=more_n"
url_arhiva <- paste0("https://web.archive.org/web/20261210170022id_/", url_dhmz)
# (za tekuci dan: url_arhiva <- url_dhmz)
html_dhmz <- file.path("podaci", "dhmz_temperatura_mora_2026-12-10.html")
if (!file.exists(html_dhmz)) {
  stop_for_status(GET(url_arhiva, UA, timeout(120), write_disk(html_dhmz, overwrite = TRUE)))
}
stranica <- read_html(html_dhmz, encoding = "UTF-8")
naslov <- grep("Temperatura mora", html_text2(html_elements(stranica, "h4")), value = TRUE)
if (!any(grepl(datum, naslov, fixed = TRUE))) stop("Stranica nije za dan ", datum, ": ", naslov)
tab <- html_table(html_element(stranica, "#table-aktualni-podaci"), convert = FALSE)
# 1. stupac: naziv postaje (+ oznaka A = plutaca s osjetnikom), ostali: termini mjerenja
dhmz <- data.frame(postaja = trimws(sub("\\*?\\s*(A|n/p)$", "", tab[[1]])),
                   T13 = suppressWarnings(as.numeric(tab[[termin]])))
dhmz <- dhmz[!is.na(dhmz$T13), ]                  # postaje s mjerenjem u 13 h

# --- A2) Koordinate mjernih mjesta (OSM Nominatim) -----------------------------
# upit za Nominatim i naziv za prikaz; jezera na Mljetu su u OSM-u oznacena kao
# zaljevi (natural=bay), a za plutacu "otvoreno more" uzima se tocka otoka Mljeta
mjesta <- data.frame(
  postaja = c("Božava", "Dubrovnik", "Komiža", "Mali Losinj", "Malinska", "Mljet-Malo jezero",
              "Mljet-Veliko jezero", "Mljet-otvoreno more", "Opatija", "Split", "Zadar",
              "Crikvenica", "Pula", "Rab", "Rovinj-Sv.Ivan", "Šibenik"),
  naziv = c("Božava", "Dubrovnik", "Komiža", "Mali Lošinj", "Malinska", "Mljet – Malo jezero",
            "Mljet – Veliko jezero", "Mljet – otvoreno more", "Opatija", "Split", "Zadar",
            "Crikvenica", "Pula", "Rab", "Rovinj", "Šibenik"),
  upit = c("Božava", "Dubrovnik", "Komiža", "Mali Lošinj", "Malinska", "Malo jezero",
           "Veliko jezero", "Mljet", "Opatija", "Split", "Zadar",
           "Crikvenica", "Pula", "Rab", "Rovinj", "Šibenik"))
if (!all(dhmz$postaja %in% mjesta$postaja)) stop("Nepoznata postaja: ", setdiff(dhmz$postaja, mjesta$postaja))
ascii <- function(x) gsub("[^A-Za-z]+", "_", chartr("čćžšđČĆŽŠĐ", "cczsdCCZSD", x))
nominatim <- function(upit) {
  dat <- file.path("podaci", "nominatim", paste0(ascii(upit), ".json"))
  if (!file.exists(dat)) {
    odgovor <- GET("https://nominatim.openstreetmap.org/search",
                   query = list(q = upit, format = "jsonv2", countrycodes = "hr",
                                `accept-language` = "hr", limit = 10),
                   UA, timeout(60))
    stop_for_status(odgovor)
    writeLines(content(odgovor, as = "text", encoding = "UTF-8"), dat, useBytes = TRUE)
    Sys.sleep(1.1)   # pravilo koristenja: max. 1 upit/s
  }
  r <- fromJSON(dat)
  r <- r[r$addresstype %in% c("city", "town", "village", "island", "bay"), ]   # naselje, otok, zaljev
  if (nrow(r) == 0) stop("Nominatim nije vratio mjesto: ", upit)
  data.frame(upit = upit, lat = round(as.numeric(r$lat[1]), 5), lon = round(as.numeric(r$lon[1]), 5))
}
podaci <- merge(dhmz, mjesta, by = "postaja", sort = FALSE)
podaci <- cbind(podaci, do.call(rbind, lapply(podaci$upit, nominatim))[, c("lat", "lon")])
# Jezera na Mljetu (Malo i Veliko jezero) zatvorena su i plitka te se u prosincu
# hlade brze od otvorenog mora, a od plutace "otvoreno more" udaljena su samo
# oko 16 km; nisu reprezentativna za obalno more i ne ulaze u model
podaci$u_modelu <- !grepl("jezero", podaci$postaja)
podaci <- podaci[order(-podaci$lat), c("postaja", "naziv", "lat", "lon", "T13", "u_modelu")]
write.csv(podaci, "DZ7_postaje.csv", row.names = FALSE, fileEncoding = "UTF-8")

# =============================================================================
# B) UCITAVANJE STRUKTURIRANIH PODATAKA I PROSTORNI MODEL (KRIGING)
# =============================================================================
P <- read.csv("DZ7_postaje.csv", fileEncoding = "UTF-8")
P <- st_transform(st_as_sf(P, coords = c("lon", "lat"), crs = 4326, remove = FALSE), HTRS)
P$X <- st_coordinates(P)[, 1]
P$Y <- st_coordinates(P)[, 2]
M <- st_drop_geometry(P[P$u_modelu, ])            # tocke modela (9 postaja)

# --- B1) Obalno podrucje RH: pojas mora do 12 NM (22,2 km) od obale ------------
# Podrucje modela je more do 12 nautickih milja od kopna i otoka sedam primorskih
# zupanija (priblizno unutarnje i teritorijalno more RH). Kopno RH (GADM, detaljno)
# i susjednih drzava (GADM, pojednostavljeno) se oduzima, a zadrzava se najveci
# povezani poligon (Jadran). GADM 4.1 se sprema u podaci/gadm.
hrv0 <- st_transform(st_as_sf(geodata::gadm("HRV", level = 0, path = "podaci", version = "4.1")), HTRS)
hrv1 <- st_as_sf(geodata::gadm("HRV", level = 1, path = "podaci", version = "4.1"))
susjedi <- st_transform(st_as_sf(geodata::gadm(c("SVN", "BIH", "MNE", "ITA"), level = 0,
                                               path = "podaci", version = "4.1", resolution = 2)), HTRS)
primorske <- c("Istarska", "Primorsko_Goranska", "Licko_Senjska", "Zadarska", "Sibensko_Kninska",
               "Splitsko_Dalmatinska", "Dubrovacko_Neretvanska")
obala <- st_transform(hrv1[ascii(hrv1$NAME_1) %in% primorske, ], HTRS)
if (nrow(obala) != 7) stop("GADM: nisu pronadene sve primorske zupanije")
kopno <- st_union(c(st_geometry(st_make_valid(hrv0)), st_geometry(st_make_valid(susjedi))))
pojas <- st_buffer(st_union(st_make_valid(obala)), 12 * 1852)
more <- st_cast(st_difference(pojas, kopno), "POLYGON")
more <- more[which.max(st_area(more))]
povrsina_km2 <- as.numeric(st_area(more)) / 1e6

# --- B2) Rasterska mreza od 80 000 tocaka (sredista celija unutar podrucja) ----
n_cilj <- 80000
h <- sqrt(povrsina_km2 * 1e6 / n_cilj)            # pocetni korak mreze [m]
for (i in 1:10) {
  mreza <- rasterize(vect(more), rast(ext(vect(more)), resolution = h, crs = paste0("EPSG:", HTRS)))
  n_tocaka <- as.numeric(global(mreza, "notNA"))
  if (abs(n_tocaka - n_cilj) <= 25) break
  h <- h * sqrt(n_tocaka / n_cilj)                 # korekcija koraka
}
grd <- as.data.frame(mreza, xy = TRUE, na.rm = TRUE)[, c("x", "y")]
names(grd) <- c("X", "Y")

# --- B3) Variogram i model ----------------------------------------------------
# Univerzalni kriging (kao na vjezbama): trend 1. reda T = b0 + b1*X + b2*Y
# (hladnije more na sjeverozapadu) i sfericni variogram ostataka trenda.
# Uz samo 9 tocaka empirijski variogram je nestabilan, pa se parametri
# (kao na vjezbama: fit.ranges = FALSE, fit.sills = FALSE) odreduju prema
# empirijskom variogramu i provjeravaju unakrsnom validacijom: RMSE se ne
# smanjuje za doseg iznad ~200 km, a prag je odabran tako da prosjecni
# kvadrat standardiziranih pogresaka (MSDR) bude ~1 (varijanca kriginga
# odgovara stvarnim pogreskama).
f.1 <- as.formula(T13 ~ X + Y)
var.smpl <- variogram(f.1, ~X + Y, data = M, cutoff = 400e3, width = 60e3)
dat.fit  <- vgm(psill = 0.8, model = "Sph", range = 200e3, nugget = 0)
trend    <- lm(f.1, data = M)

# --- B4) Vrednovanje: unakrsna validacija (leave-one-out) ----------------------
f.0 <- as.formula(T13 ~ 1)
fit.ok <- fit.variogram(variogram(f.0, ~X + Y, data = M, cutoff = 400e3, width = 60e3),
                        vgm(3, "Sph", 300e3, 0.3))
cv <- function(f, model) {
  r <- krige.cv(f, ~X + Y, data = M, model = model, verbose = FALSE)
  c(ME = mean(r$residual), RMSE = sqrt(mean(r$residual^2)), MSDR = mean(r$zscore^2))
}
modeli <- data.frame(
  model = c("obični kriging", "samo trend (regresija)", "univerzalni kriging"),
  trend = c("T ~ 1", "T ~ X + Y", "T ~ X + Y"),
  variogram = c(sprintf("Sph, nugget %.2f, prag %.2f, doseg %.0f km", fit.ok$psill[1],
                        fit.ok$psill[2], fit.ok$range[2] / 1000),
                "samo nugget", "Sph, nugget 0, prag 0.8, doseg 200 km"),
  round(rbind(cv(f.0, fit.ok), cv(f.1, vgm(var(resid(trend)), "Nug", 0)), cv(f.1, dat.fit)), 4))
write.csv(modeli, "DZ7_model.csv", row.names = FALSE, fileEncoding = "UTF-8")

# --- B5) Kriging na mrezi: prognoza, varijanca, 95 % podrucje pouzdanosti ------
dat.krg <- krige(f.1, ~X + Y, data = M, newdata = grd, model = dat.fit, debug.level = 0)
dat.krg$ci95 <- 1.96 * sqrt(dat.krg$var1.var)    # polusirina 95 % intervala [°C]
r <- rast(dat.krg[, c("X", "Y", "var1.pred", "var1.var", "ci95")], type = "xyz",
          crs = paste0("EPSG:", HTRS))
names(r) <- c("prognoza", "varijanca", "ci95")
raspon <- sapply(dat.krg[, c("var1.pred", "var1.var", "ci95")], range)

cat(sprintf("Postaje s mjerenjem u %s h (%s): %d, u modelu: %d\n", termin, datum, nrow(podaci), nrow(M)))
print(podaci, row.names = FALSE)
cat(sprintf("\nObalno more: %.0f km2, mreza: %d tocaka, korak %.0f m\n", povrsina_km2, n_tocaka, h))
print(summary(trend)$coefficients)
print(var.smpl[, c("np", "dist", "gamma")])
print(modeli, digits = 3)
print(raspon)
# udio podrucja s uskim intervalom pouzdanosti i s prognozom izvan raspona mjerenja
udio_ci1   <- mean(dat.krg$ci95 <= 1)
udio_izvan <- mean(dat.krg$var1.pred > max(M$T13) | dat.krg$var1.pred < min(M$T13))
cat(sprintf("Udio podrucja: CI <= 1 °C %.1f %%, prognoza izvan raspona mjerenja %.1f %%\n",
            100 * udio_ci1, 100 * udio_izvan))

# --- B6) Slika: prognoza, varijanca, 95 % podrucje pouzdanosti i variogram ------
bb <- st_bbox(more)
xlim <- c(bb[["xmin"]], bb[["xmax"]]) + c(-4e3, 4e3)
ylim <- c(bb[["ymin"]], bb[["ymax"]]) + c(-4e3, 4e3)
zarez <- function(x, d = 1) formatC(x, format = "f", digits = d, decimal.mark = ",")
# polozaj oznake uz tocku (1 ispod, 2 lijevo, 3 iznad, 4 desno)
poz <- c("Opatija" = 4, "Malinska" = 4, "Mali Losinj" = 2, "Božava" = 2, "Zadar" = 4,
         "Split" = 3, "Komiža" = 2, "Mljet-otvoreno more" = 1, "Dubrovnik" = 3)
karta <- function(sloj, granice, boje, naslov, legenda, oznake, vrijednosti = FALSE) {
  par(mar = c(0.1, 0.1, 1.2, 0.1))
  plot.new(); plot.window(xlim, ylim, asp = 1, xaxs = "i", yaxs = "i")
  plot(st_geometry(susjedi), col = "#eeeeee", border = "#bbbbbb", lwd = 0.4, add = TRUE)
  plot(sloj, breaks = granice, col = boje, legend = FALSE, axes = FALSE, add = TRUE, maxcell = 2e6)
  do.call(clip, as.list(par("usr")))               # terra ostavlja podrucje crtanja na rasteru
  plot(st_geometry(hrv0), col = "#dddddd", border = "#999999", lwd = 0.4, add = TRUE)
  tocke <- P[P$u_modelu, ]
  points(tocke$X, tocke$Y, pch = 21, bg = "white", col = "#191919", cex = 0.9, lwd = 0.8)
  if (vrijednosti) {
    text(tocke$X, tocke$Y, zarez(tocke$T13), pos = poz[tocke$postaja], offset = 0.35,
         cex = 0.9, col = "#191919")
    izvan <- P[!P$u_modelu, ]
    points(izvan$X, izvan$Y, pch = 4, col = "#191919", cex = 0.8, lwd = 0.9)
    x0 <- xlim[2] - 120e3; y0 <- ylim[2] - 25e3     # mjerilo 100 km
    segments(x0, y0, x0 + 100e3, y0, lwd = 1.5, col = "#191919", lend = 1)
    segments(c(x0, x0 + 100e3), y0, c(x0, x0 + 100e3), y0 + 5e3, lwd = 1.5, col = "#191919")
    text(x0 + 50e3, y0, "100 km", pos = 3, offset = 0.4, cex = 0.85, col = "#191919")
  }
  legend("bottomleft", inset = c(0.005, 0.01), fill = boje, border = NA, legend = oznake,
         title = legenda, title.adj = 0, bty = "n", cex = 0.8, y.intersp = 0.9,
         x.intersp = 0.5, text.col = "#191919")
  box(col = "#999999", lwd = 0.6)
  title(naslov, adj = 0, font.main = 1, cex.main = 1.05, col.main = "#191919", line = 0.3)
}
raspon_oznake <- function(g, d) paste(zarez(head(g, -1), d), "–", zarez(g[-1], d))
# temperatura: razredi od 0,5 °C do 17,5 °C, iznad toga jedan razred (ekstrapolacija)
g_t  <- c(seq(floor(raspon[1, 1] * 2) / 2, 17.5, by = 0.5), ceiling(raspon[2, 1] * 10) / 10)
o_t  <- c(raspon_oznake(head(g_t, -1), 1), paste(">", zarez(17.5)))
g_v  <- pretty(c(0, raspon[2, 2]), n = 7)
g_ci <- pretty(c(0, raspon[2, 3]), n = 6)
png("DZ7_kriging.png", width = 16, height = 13.6, units = "cm", res = 300, type = "cairo")
par(mfrow = c(2, 2), family = "sans", cex = 0.62)
karta(r$prognoza, g_t, hcl.colors(length(g_t) - 1, "RdYlBu", rev = TRUE),
      "a) Prognoza temperature mora u 13 h", "T [°C]", o_t, vrijednosti = TRUE)
karta(r$varijanca, g_v, hcl.colors(length(g_v) - 1, "Reds", rev = TRUE),
      "b) Prostorna varijanca kriginga", "Varijanca [°C²]", raspon_oznake(g_v, 1))
karta(r$ci95, g_ci, hcl.colors(length(g_ci) - 1, "YlOrRd", rev = TRUE),
      "c) 95 % područje pouzdanosti (±1,96 σ)", "Polu-širina [°C]", raspon_oznake(g_ci, 1))
par(mar = c(3, 3.3, 1.2, 0.6), mgp = c(1.9, 0.5, 0), las = 1, col.axis = "#666666", fg = "#666666")
op <- options(OutDec = ",")
model_linija <- variogramLine(dat.fit, maxdist = 420e3, n = 200)
plot(var.smpl$dist / 1000, var.smpl$gamma, pch = 21, bg = "#9dc8f7", col = "#1b64be", cex = 1.1,
     xlim = c(0, 420), ylim = c(0, 1.3), xaxs = "i", yaxs = "i", xlab = "Udaljenost [km]",
     ylab = "Semivarijanca [°C²]", col.lab = "#191919")
lines(model_linija$dist / 1000, model_linija$gamma, col = "#f47230", lwd = 2)
text(var.smpl$dist / 1000, var.smpl$gamma, var.smpl$np, pos = 3, offset = 0.5, cex = 0.9, col = "#666666")
legend("topleft", bty = "n", text.col = "#191919", pch = c(21, NA), pt.bg = c("#9dc8f7", NA),
       col = c("#1b64be", "#f47230"), lty = c(NA, 1), lwd = c(NA, 2), cex = 0.9,
       legend = c("empirijski (uz broj parova)", "sferični model"))
title("d) Variogram ostataka trenda", adj = 0, font.main = 1, cex.main = 1.05, col.main = "#191919", line = 0.3)
options(op)
invisible(dev.off())
