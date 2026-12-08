# =============================================================================
# Usluge zasnovane na lokaciji - Domaca zadaca 5 (LV17)
# Tehnicki fakultet Sveucilista u Rijeci
#
# Zadatak: Kreirati CSV tablicu prostornih podataka za sve zupanije u Hrvatskoj
# sa stupcima (1) geografska sirina i (2) geografska duzina sredista zupanije
# (OSM Nominatim) te (3) godisnji BDP u 2015. godini (HGK). U R-u izracunati
# Moranov I koeficijent (1) izravno, funkcijom moran(), i (2) Monte Carlo
# simulacijom, funkcijom moran.mc().
#
# Podaci:
#  - srediste zupanije: tocka (lat, lon) koju OSM Nominatim vraca za granicu
#    zupanije (boundary=administrative); uz nju se preuzimaju oznaka ISO 3166-2
#    i pojednostavljeni obris zupanije (samo za kartu). Pravila koristenja:
#    najvise 1 upit u sekundi i zaglavlje User-Agent. Odgovori se spremaju u
#    'podaci/nominatim', pa se usluga kod ponovnog pokretanja ne poziva iznova;
#  - BDP 2015.: HGK, "BDP po zupanijama" (travanj 2018.), Tablica 1, u tis. kn,
#    tekuce cijene (izvor DZS); tablica se cita iz PDF-a knjiznicom pdftools;
#  - obris kopna RH (samo za kartu): GADM 4.1, knjiznica geodata.
#
# Rezultati (u radnom direktoriju):
#   DZ5_zupanije.csv - CSV tablica prostornih podataka (21 zupanija)
#   DZ5_moran.csv    - Moranov I: moran(), moran.test() i moran.mc()
#   DZ5_moran.png    - karta BDP-a i Monte Carlo raspodjela Moranova I
# =============================================================================

rm(list = ls())

# --- Radni direktorij --------------------------------------------------------
# Alternativa, kao na vjezbama: setwd('G:\\Usluge zasnovane na lokaciji\\DZ5\\')
skripta <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
if (length(skripta) == 1) {
  setwd(dirname(normalizePath(skripta)))
} else if (!is.null(sys.frame(1)$ofile)) {
  setwd(dirname(normalizePath(sys.frame(1)$ofile)))
}

# --- Knjiznice ---------------------------------------------------------------
# install.packages(c("spdep", "raster", "sf", "httr", "jsonlite", "pdftools", "geodata"))
suppressPackageStartupMessages({
  library(spdep)      # tezinske matrice, moran(), moran.test(), moran.mc()
  library(sf)         # obrisi zupanija (karta)
  library(httr)       # HTTP upiti prema usluzi Nominatim i HGK
  library(jsonlite)   # citanje odgovora usluge Nominatim
})
if (!interactive()) pdf(NULL)   # bez datoteke Rplots.pdf kod Rscript poziva

UA <- user_agent("RiTeh-LBS-DZ5/1.0 (studentska domaca zadaca, R httr)")
dir.create(file.path("podaci", "nominatim"), recursive = TRUE, showWarnings = FALSE)

# =============================================================================
# A) CSV TABLICA PROSTORNIH PODATAKA
# =============================================================================

# --- A1) BDP po zupanijama u 2015. (HGK, Tablica 1 na 4. stranici) ----------
url_hgk <- "https://www.hgk.hr/documents/bdp-po-zupanijama-u-2015-godini-final25ad8955342dfa.pdf"
pdf_hgk <- file.path("podaci", "bdp_zupanije_2015.pdf")
if (!file.exists(pdf_hgk)) {
  stop_for_status(GET(url_hgk, UA, timeout(120), write_disk(pdf_hgk, overwrite = TRUE)))
}
redci <- strsplit(pdftools::pdf_text(pdf_hgk)[4], "\n")[[1]]
# redak tablice: naziv, BDP 2008., BDP 2015. (tis. kn), promjena [%],
#                BDP po stanovniku 2008., 2015. (kn), promjena [%]
uzorak <- paste0("^\\s*(Republika Hrvatska|Grad Zagreb|\\S+ županija)\\s+",
                 "([0-9.]+)\\s+([0-9.]+)\\s+(-?[0-9]+,[0-9])\\s+",
                 "([0-9.]+)\\s+([0-9.]+)\\s+(-?[0-9]+,[0-9])\\s*$")
m <- regmatches(redci, regexec(uzorak, redci))
m <- do.call(rbind, m[lengths(m) > 0])
broj <- function(x) as.numeric(gsub(".", "", x, fixed = TRUE))   # 113.198.655 -> 113198655
bdp <- data.frame(zupanija = m[, 2], bdp_2015_tis_kn = broj(m[, 4]))
bdp_RH <- bdp$bdp_2015_tis_kn[bdp$zupanija == "Republika Hrvatska"]
bdp <- bdp[bdp$zupanija != "Republika Hrvatska", ]
if (nrow(bdp) != 21) stop("Tablica 1 nije procitana: ", nrow(bdp), " zupanija")
# provjera: zbroj zupanija prema ukupnom BDP-u RH (razlika samo zbog zaokruzivanja)
razlika_RH <- sum(bdp$bdp_2015_tis_kn) - bdp_RH

# --- A2) Sredista zupanija (OSM Nominatim) ------------------------------------
# Sluzbeni redoslijed i oznake zupanija (ISO 3166-2:HR); provjeravaju se prema
# oznaci u OSM-u gdje ona postoji
iso <- c("Zagrebačka županija" = "HR-01", "Krapinsko-zagorska županija" = "HR-02",
         "Sisačko-moslavačka županija" = "HR-03", "Karlovačka županija" = "HR-04",
         "Varaždinska županija" = "HR-05", "Koprivničko-križevačka županija" = "HR-06",
         "Bjelovarsko-bilogorska županija" = "HR-07", "Primorsko-goranska županija" = "HR-08",
         "Ličko-senjska županija" = "HR-09", "Virovitičko-podravska županija" = "HR-10",
         "Požeško-slavonska županija" = "HR-11", "Brodsko-posavska županija" = "HR-12",
         "Zadarska županija" = "HR-13", "Osječko-baranjska županija" = "HR-14",
         "Šibensko-kninska županija" = "HR-15", "Vukovarsko-srijemska županija" = "HR-16",
         "Splitsko-dalmatinska županija" = "HR-17", "Istarska županija" = "HR-18",
         "Dubrovačko-neretvanska županija" = "HR-19", "Međimurska županija" = "HR-20",
         "Grad Zagreb" = "HR-21")
if (!setequal(names(iso), bdp$zupanija)) stop("Nazivi zupanija iz HGK ne odgovaraju popisu")
ascii <- function(x) gsub("[^A-Za-z]+", "_", chartr("čćžšđČĆŽŠĐ", "cczsdCCZSD", x))
nominatim <- function(naziv) {
  dat <- file.path("podaci", "nominatim", paste0(ascii(naziv), ".json"))
  if (!file.exists(dat)) {
    odgovor <- GET("https://nominatim.openstreetmap.org/search",
                   query = list(q = naziv, format = "jsonv2", countrycodes = "hr",
                                `accept-language` = "hr", extratags = 1, limit = 5,
                                polygon_geojson = 1, polygon_threshold = 0.005),
                   UA, timeout(60))
    stop_for_status(odgovor)
    writeLines(content(odgovor, as = "text", encoding = "UTF-8"), dat, useBytes = TRUE)
    Sys.sleep(1.1)   # pravilo koristenja: max. 1 upit/s
  }
  r <- Filter(function(z) z$category == "boundary" && z$type == "administrative",
              fromJSON(dat, simplifyVector = FALSE))
  if (length(r) == 0) stop("Nominatim nije vratio granicu zupanije: ", naziv)
  r <- r[[1]]
  iso_osm <- r$extratags$`ISO3166-2`
  if (!is.null(iso_osm) && iso_osm != iso[[naziv]]) stop("Oznaka ISO u OSM-u: ", naziv, " ", iso_osm)
  obris <- st_read(paste0('{"type":"Feature","properties":{},"geometry":',
                          toJSON(r$geojson, auto_unbox = TRUE, digits = NA), "}"), quiet = TRUE)
  st_sf(zupanija = naziv, oznaka = iso[[naziv]],
        lat = as.numeric(r$lat), lon = as.numeric(r$lon),
        osm = paste(r$osm_type, r$osm_id), geometry = st_geometry(obris))
}
zupanije <- do.call(rbind, lapply(bdp$zupanija, nominatim))
zupanije <- merge(zupanije, bdp, by = "zupanija")
zupanije <- zupanije[order(zupanije$oznaka), ]    # HR-01 ... HR-21

podaci <- st_drop_geometry(zupanije)[, c("oznaka", "zupanija", "lat", "lon", "bdp_2015_tis_kn")]
podaci$lat <- round(podaci$lat, 5)
podaci$lon <- round(podaci$lon, 5)
write.csv(podaci, "DZ5_zupanije.csv", row.names = FALSE, fileEncoding = "UTF-8")

# =============================================================================
# B) MORANOV I KOEFICIJENT (iz CSV tablice)
# =============================================================================
z <- read.csv("DZ5_zupanije.csv", fileEncoding = "UTF-8")
n <- nrow(z)
y <- z$bdp_2015_tis_kn / 1e6                  # BDP 2015. [mlrd. kn]

# --- B1) Matrica tezinskih koeficijenata: inverzna udaljenost (LV17) ---------
# Udaljenosti sredista na elipsoidu WGS84 [km]; w_ij = 1/d_ij, w_ii = 0
d <- raster::pointDistance(cbind(z$lon, z$lat), lonlat = TRUE) / 1000
d <- as.matrix(as.dist(d))                    # donji trokut -> puna simetricna matrica
wm <- 1 / d
diag(wm) <- 0
# stil 'B' (kao na vjezbama): tezine se ne normiraju, ostaju w_ij = 1/d_ij
ww <- mat2listw(wm, row.names = z$oznaka, style = "B")

# --- B2) (1) Izravno: moran() -------------------------------------------------
mi <- moran(y, ww, n = length(ww$neighbours), S0 = Szero(ww))
EI <- -1 / (n - 1)                            # ocekivanje uz H0
# provjera izravnim racunom po formuli s predavanja
dy <- y - mean(y)
pmw <- wm * outer(dy, dy)                     # w_ij (y_i - y_sr)(y_j - y_sr)
mi_formula <- n / sum(dy^2) * sum(pmw) / sum(wm)
stopifnot(isTRUE(all.equal(mi_formula, mi$I)))
# doprinos parova s Gradom Zagrebom i ostalih parova brojniku (sum pmw)
zg <- z$oznaka == "HR-21"
doprinos_zg <- sum(pmw[zg, ]) + sum(pmw[!zg, zg])
doprinos_ostali <- sum(pmw[!zg, !zg])
# analiticki test znacajnosti (pretpostavka normalnosti / randomizacije)
t_norm <- moran.test(y, ww, randomisation = FALSE)
t_rand <- moran.test(y, ww, randomisation = TRUE)

# --- B3) (2) Monte Carlo simulacija: moran.mc() -------------------------------
# H0: vrijednosti su prostorno slucajno rasporedene; H1 (alternative = "greater"):
# pozitivna prostorna autokorelacija. p = (broj simulacija s I >= I_opaz + 1) / (nsim + 1)
nsim <- c(99, 999, 9999)
set.seed(2026)
mc <- lapply(nsim, function(k) moran.mc(y, ww, nsim = k))
# ponovljivost: raspon p-vrijednosti u 100 ponavljanja svake simulacije
ponavljanja <- 100
raspon_p <- sapply(nsim, function(k)
  range(replicate(ponavljanja, moran.mc(y, ww, nsim = k)$p.value)))

rezultati <- data.frame(
  metoda = c("moran()", "moran.test(), normalnost", "moran.test(), randomizacija",
             paste0("moran.mc(), nsim = ", nsim)),
  I = c(mi$I, t_norm$estimate[1], t_rand$estimate[1], sapply(mc, `[[`, "statistic")),
  E_I = EI,
  z = c(NA, t_norm$statistic, t_rand$statistic, rep(NA, length(nsim))),
  p = c(NA, t_norm$p.value, t_rand$p.value, sapply(mc, `[[`, "p.value")),
  p_min = c(rep(NA, 3), raspon_p[1, ]),
  p_max = c(rep(NA, 3), raspon_p[2, ]),
  rang = c(rep(NA, 3), sapply(mc, `[[`, "parameter"))
)
write.csv(rezultati, "DZ5_moran.csv", row.names = FALSE, fileEncoding = "UTF-8")

cat(sprintf("Zbroj zupanija - BDP RH = %+.0f tis. kn\n", razlika_RH))
print(podaci, right = FALSE)
cat(sprintf("\nmoran(): I = %.4f, K = %.3f, E[I] = %.4f\n", mi$I, mi$K, EI))
cat(sprintf("Brojnik: parovi s Gradom Zagrebom %.1f, ostali parovi %.1f\n", doprinos_zg, doprinos_ostali))
print(rezultati, digits = 4)

# --- B4) Slika: karta BDP-a i Monte Carlo raspodjela Moranova I ---------------
razredi <- c(0, 5, 10, 20, 30, Inf)           # mlrd. kn
boje <- c("#cce3fd", "#84b9f3", "#338ced", "#1b64be", "#0e3d7e")   # jednobojna skala
# Granice zupanija u OSM-u ukljucuju i teritorijalno more, pa se za kartu
# obrezuju obrisom kopna RH (GADM 4.1, razina 0, knjiznica geodata)
kopno <- st_as_sf(geodata::gadm("HRV", level = 0, path = "podaci"))
karta <- st_intersection(st_set_agr(st_make_valid(st_transform(zupanije, 3765)), "constant"),
                         st_geometry(st_make_valid(st_transform(kopno, 3765))))   # HTRS96/TM
razred <- cut(karta$bdp_2015_tis_kn / 1e6, razredi, right = FALSE)
tocke <- st_transform(st_as_sf(podaci, coords = c("lon", "lat"), crs = 4326), 3765)

stari_OutDec <- options(OutDec = ",")         # decimalni zarez na osima
png("DZ5_moran.png", width = 16, height = 7.6, units = "cm", res = 300, type = "cairo")
par(mfrow = c(1, 2), mar = c(0.2, 0.2, 1.6, 0.2), col.axis = "#666666", fg = "#666666",
    family = "sans", cex = 0.7)
plot(st_geometry(karta), col = boje[razred], border = "white", lwd = 0.6)
plot(st_geometry(tocke), pch = 21, bg = "white", col = "#191919", cex = 1.75, add = TRUE)
text(st_coordinates(tocke), labels = as.integer(sub("HR-", "", tocke$oznaka)),
     cex = 0.58, col = "#191919")
legend("bottomleft", fill = boje, border = "white", bty = "n", cex = 0.85,
       title = "BDP 2015. [mlrd. kn]", title.adj = 0, text.col = "#191919",
       legend = c("< 5", "5 – 10", "10 – 20", "20 – 30", "≥ 30 (Grad Zagreb)"))
title("a) Središta županija i BDP 2015.", adj = 0, font.main = 1, col.main = "#191919")

par(mar = c(3.2, 3.6, 1.6, 0.6), mgp = c(2.1, 0.6, 0), las = 1)
sim <- mc[[length(nsim)]]$res[seq_len(tail(nsim, 1))]   # bez opazene vrijednosti
h <- hist(sim, breaks = 40, plot = FALSE)
plot(h, col = "#9dc8f7", border = "white", main = "", ylim = c(0, 1.3 * max(h$counts)),
     xlab = "Moranov I", ylab = "Broj simulacija", col.lab = "#191919")
abline(v = EI, lty = 2, lwd = 1.2, col = "#666666")
abline(v = mi$I, lwd = 2, col = "#f47230")
legend("topright", bty = "n", cex = 0.85, text.col = "#191919",
       lty = c(1, 2), lwd = c(2, 1.2), col = c("#f47230", "#666666"),
       legend = c(sprintf("opaženi I = %s", formatC(mi$I, format = "f", digits = 3, decimal.mark = ",")),
                  sprintf("E[I] = %s", formatC(EI, format = "f", digits = 3, decimal.mark = ","))))
title(sprintf("b) moran.mc(), nsim = %d", tail(nsim, 1)), adj = 0, font.main = 1, col.main = "#191919")
invisible(dev.off())
options(stari_OutDec)
