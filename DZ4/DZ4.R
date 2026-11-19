# =============================================================================
# Usluge zasnovane na lokaciji - Domaca zadaca 4 (LV14)
# Tehnicki fakultet Sveucilista u Rijeci
#
# Zadatak: Koristeci prikazane primjere, razviti R skriptu za interaktivni
# prikaz otoka po izboru i barem pet naselja na istom otoku. Koristiti R
# knjiznicu tmap i bazu prostornih podataka OpenTopoMap.
#
# Odabrani otok: Pag. Naselja: sjedista svih cetiriju jedinica lokalne
# samouprave na otoku (Grad Novalja, Grad Pag, opcine Kolan i Povljana) i
# Lun na sjeverozapadnom vrhu otoka.
#
# Podaci:
#  - obris otoka i polozaji naselja: geokodiranje uslugom OSM Nominatim
#    (https://nominatim.org/release-docs/latest/api/Search/). Pravila
#    koristenja: najvise 1 upit u sekundi i zaglavlje User-Agent. Odgovori se
#    spremaju u 'podaci/nominatim', pa se usluga kod ponovnog pokretanja ne
#    poziva iznova;
#  - kartografska podloga: OpenTopoMap (tm_basemap), ucitava se s interneta.
#
# Rezultati (u radnom direktoriju):
#   DZ4_karta_Pag.html - interaktivna karta (tmap, nacin "view")
#   DZ4_karta_Pag.png  - snimka zaslona interaktivne karte (webshot2)
#   DZ4_naselja.csv    - naselja i koordinate (WGS84)
# =============================================================================

rm(list = ls())

# --- Radni direktorij --------------------------------------------------------
# Alternativa, kao na vjezbama: setwd('G:\\Usluge zasnovane na lokaciji\\DZ4\\')
skripta <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
if (length(skripta) == 1) {
  setwd(dirname(normalizePath(skripta)))
} else if (!is.null(sys.frame(1)$ofile)) {
  setwd(dirname(normalizePath(sys.frame(1)$ofile)))
}

# --- Knjiznice ---------------------------------------------------------------
# install.packages(c("tmap", "sf", "httr", "webshot2"))
library(sf)         # prostorni vektorski podaci
library(tmap)       # staticke i interaktivne karte (tmap 4)
library(httr)       # HTTP upiti prema usluzi Nominatim
if (!interactive()) pdf(NULL)   # bez datoteke Rplots.pdf kod Rscript poziva

UA <- user_agent("RiTeh-LBS-DZ4/1.0 (studentska domaca zadaca, R httr)")
dir_nominatim <- file.path("podaci", "nominatim")
dir.create(dir_nominatim, recursive = TRUE, showWarnings = FALSE)

# --- Geokodiranje uslugom OSM Nominatim ---------------------------------------
# Odgovor u formatu GeoJSON cita se izravno kao sf objekt.
nominatim <- function(datoteka, ...) {
  datoteka <- file.path(dir_nominatim, datoteka)
  if (!file.exists(datoteka)) {
    odgovor <- GET("https://nominatim.openstreetmap.org/search",
                   query = list(format = "geojson", countrycodes = "hr",
                                `accept-language` = "hr", ...),
                   UA, timeout(60))
    stop_for_status(odgovor)
    writeLines(content(odgovor, as = "text", encoding = "UTF-8"), datoteka, useBytes = TRUE)
    Sys.sleep(1.1)   # pravilo koristenja: max. 1 upit/s
  }
  st_read(datoteka, quiet = TRUE)
}

# --- 1) Otok Pag: obris (poligon OSM relacije place=island) -------------------
# polygon_threshold = 0.0002 deg (~20 m) pojednostavljuje obalnu crtu
otok <- nominatim("otok_Pag.geojson", q = "otok Pag", polygon_geojson = 1,
                  polygon_threshold = 0.0002, limit = 1)
otok <- otok[otok$category == "place" & otok$type == "island", ]
if (nrow(otok) != 1) stop("Nominatim nije vratio poligon otoka Paga")
otok$naziv <- "Otok Pag"
# povrsina u projekciji HTRS96/TM (EPSG:3765), sluzbenoj projekciji RH
otok$povrsina_km2 <- round(as.numeric(st_area(st_transform(otok, 3765))) / 1e6, 1)
okvir <- st_bbox(otok)

# --- 2) Naselja: od sjeverozapada prema jugoistoku otoka ----------------------
# Otok je podijeljen izmedu dviju zupanija (Licko-senjske i Zadarske).
naselja <- data.frame(
  br      = 1:5,
  naziv   = c("Lun", "Novalja", "Kolan", "Pag", "Povljana"),
  jls     = c("Grad Novalja", "Grad Novalja", "Općina Kolan", "Grad Pag", "Općina Povljana"),
  zupanija = c("Ličko-senjska", "Ličko-senjska", "Zadarska", "Zadarska", "Zadarska"),
  vrsta   = factor(c("naselje", "grad", "općinsko središte", "grad", "općinsko središte"),
                   levels = c("grad", "općinsko središte", "naselje")),
  stringsAsFactors = FALSE
)

# Pretraga je ogranicena na pravokutnik oko otoka (viewbox, bounded = 1), a
# prihvaca se prvi rezultat koji lezi unutar poligona otoka.
geokodiraj <- function(naziv) {
  r <- nominatim(sprintf("naselje_%s.geojson", naziv), q = naziv,
                 featureType = "settlement", bounded = 1, limit = 5,
                 viewbox = paste(okvir[c("xmin", "ymax", "xmax", "ymin")], collapse = ","))
  r <- r[lengths(st_within(r, otok)) > 0, ]
  if (nrow(r) == 0) stop("Naselje nije pronadeno na otoku: ", naziv)
  r[1, ]
}
rezultati <- do.call(rbind, lapply(naselja$naziv, geokodiraj))
xy <- st_coordinates(rezultati)
naselja$lat <- round(xy[, "Y"], 5)
naselja$lon <- round(xy[, "X"], 5)
naselja$osm <- paste(rezultati$osm_type, rezultati$osm_id)
naselja_sf <- st_as_sf(naselja, coords = c("lon", "lat"), crs = 4326, remove = FALSE)

# zracna udaljenost krajnjih naselja (Lun - Povljana) [km]
udaljenost_km <- as.numeric(st_distance(naselja_sf[1, ], naselja_sf[nrow(naselja_sf), ])) / 1000

print(naselja, right = FALSE)
cat(sprintf("\nPovrsina otoka (poligon OSM, HTRS96/TM): %.1f km2\n", otok$povrsina_km2))
cat(sprintf("Udaljenost %s - %s: %.1f km\n", naselja$naziv[1], tail(naselja$naziv, 1), udaljenost_km))
write.csv(naselja, "DZ4_naselja.csv", row.names = FALSE, fileEncoding = "UTF-8")

# --- 3) Interaktivna karta (tmap, nacin "view", podloga OpenTopoMap) ----------
tmap_mode("view")

# Pocetni prikaz: okvir otoka prosiren prema zapadu i sjeveru, da naslov i
# gumbi u gornjem lijevom kutu ne prekriju Lun
okvir_prikaza <- okvir + c(-0.10, 0, 0.02, 0.05)

karta <-
  tm_basemap(server = "OpenTopoMap") +
  tm_shape(otok, name = "Otok Pag", bbox = okvir_prikaza) +
  tm_polygons(fill = "#b2182b", fill_alpha = 0.06, col = "#b2182b", lwd = 2.5,
              id = "naziv", popup = tm_popup(vars = c("Površina [km²]" = "povrsina_km2"))) +
  tm_shape(naselja_sf, name = "Naselja") +
  tm_symbols(fill = "vrsta",
             fill.scale = tm_scale_categorical(
               values = c("grad" = "#b2182b", "općinsko središte" = "#2166ac",
                          "naselje" = "#1b7837")),
             fill.legend = tm_legend(title = "Naselje", position = c("left", "bottom")),
             col = "white", lwd = 1.5, size = 1.3, id = "naziv",
             popup = tm_popup(vars = c("Jedinica lokalne samouprave" = "jls",
                                       "Županija" = "zupanija",
                                       "Geografska širina φ [°]" = "lat",
                                       "Geografska dužina λ [°]" = "lon"))) +
  tm_text("naziv", size = 1.2, col = "#1a1a1a", ymod = 0.6) +
  tm_minimap(position = c("right", "top")) +
  tm_title("Otok Pag – odabrana naselja")

# Nacin "view" gradi kartu knjiznicom leaflet. tm_scalebar() u tom nacinu
# prikazuje i milje, pa se mjerilo (samo metricko) dodaje izravno u leaflet.
karta_html <- tmap_leaflet(karta) |>
  leaflet::addScaleBar(position = "bottomleft",
                       options = leaflet::scaleBarOptions(imperial = FALSE))
htmlwidgets::saveWidget(karta_html, "DZ4_karta_Pag.html", selfcontained = TRUE,
                        title = "DZ4 - Otok Pag")
if (interactive()) print(karta_html)   # prikaz u RStudio Viewer / pregledniku

# --- 4) Snimka zaslona interaktivne karte (za izvjestaj) ----------------------
# webshot2 otvara HTML u pregledniku Chrome bez sucelja i sprema PNG.
if (requireNamespace("webshot2", quietly = TRUE)) {
  webshot2::webshot("DZ4_karta_Pag.html", "DZ4_karta_Pag.png",
                    vwidth = 1100, vheight = 1000, zoom = 2, delay = 8)
}
