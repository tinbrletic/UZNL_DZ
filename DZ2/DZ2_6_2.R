# =============================================================================
# Usluge zasnovane na lokaciji - Domaca zadaca 2 (LV4), zadatak 6.2
# Tehnicki fakultet Sveucilista u Rijeci
#
# Zadatak: Unesite navedene koordinate objekata u Google Maps ili Open Street
# Map Nominatim uslugu. Koji se objekti nalaze na tim mjestima i u kojim
# gradovima i drzavama?
#   A: N44.977998, E14.738325     D: N42.358894, W71.057443
#   B: N51.501056, W0.177398      E: N34.1383,   W118.0379
#   C: N39.9809427, E116.341      F: N45.337713, E14.425806
#
# Postupak:
#  1) obrnuto geokodiranje (reverse geocoding) programskim pristupom OSM
#     Nominatim usluzi (https://nominatim.org/release-docs/latest/api/Reverse/)
#     -> najblizi OSM objekt i adresa (naselje, regija, drzava);
#  2) dopunski upit Overpass API usluzi (is_in) -> imenovane povrsine OSM-a
#     (kampus, gradevina, park ...) unutar kojih tocka lezi. Nominatim vraca
#     najblizi objekt, koji moze biti i sitan (npr. klupa ili autobusno
#     stajaliste), pa is_in pomaze utvrditi u kojem se objektu tocka nalazi.
#
# Pravila koristenja: Nominatim najvise 1 upit u sekundi, obavezno zaglavlje
# User-Agent; Overpass ogranicava broj upita (HTTP 429). Odgovori se spremaju
# u 'podaci/nominatim' i 'podaci/overpass' pa se usluge kod ponovnog
# pokretanja ne pozivaju iznova.
#
# Rezultati (u radnom direktoriju):
#   DZ2_6_2_nominatim.csv   - rezultati obrnutog geokodiranja
#   DZ2_6_2_karta.png       - polozaj tocaka A-F na karti svijeta
# =============================================================================

rm(list = ls())

# --- Radni direktorij --------------------------------------------------------
skripta <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
if (length(skripta) == 1) {
  setwd(dirname(normalizePath(skripta)))
} else if (!is.null(sys.frame(1)$ofile)) {
  setwd(dirname(normalizePath(sys.frame(1)$ofile)))
}

# --- Knjiznice ---------------------------------------------------------------
# install.packages(c("httr", "jsonlite", "rworldmap"))
library(httr)       # HTTP upiti prema web uslugama
library(jsonlite)   # obrada JSON odgovora
library(rworldmap)  # karta svijeta (ucitava i paket sp)

UA <- user_agent("RiTeh-LBS-DZ2/1.0 (studentska domaca zadaca, R httr)")
dir_nominatim <- file.path("podaci", "nominatim")
dir_overpass  <- file.path("podaci", "overpass")
dir.create(dir_nominatim, recursive = TRUE, showWarnings = FALSE)
dir.create(dir_overpass,  recursive = TRUE, showWarnings = FALSE)

# --- Zadane koordinate (N/E pozitivno, S/W negativno) ------------------------
tocke <- data.frame(
  oznaka = c("A", "B", "C", "D", "E", "F"),
  lat    = c(44.977998, 51.501056, 39.9809427, 42.358894, 34.1383, 45.337713),
  lon    = c(14.738325, -0.177398, 116.341, -71.057443, -118.0379, 14.425806)
)

# --- 1) Nominatim: obrnuto geokodiranje --------------------------------------
nominatim_reverse <- function(oznaka, lat, lon) {
  datoteka <- file.path(dir_nominatim, sprintf("%s.json", oznaka))
  if (!file.exists(datoteka)) {
    odgovor <- GET(
      "https://nominatim.openstreetmap.org/reverse",
      query = list(format = "jsonv2", lat = lat, lon = lon, zoom = 18,
                   addressdetails = 1, namedetails = 1, extratags = 1,
                   `accept-language` = "hr,en"),
      UA
    )
    stop_for_status(odgovor)
    writeLines(content(odgovor, as = "text", encoding = "UTF-8"), datoteka, useBytes = TRUE)
    Sys.sleep(1.1)   # pravilo koristenja: max. 1 upit/s
  }
  fromJSON(datoteka)
}

# --- 2) Overpass: imenovane povrsine koje sadrze tocku ------------------------
posluzitelji_overpass <- c("https://overpass-api.de/api/interpreter",
                           "https://overpass.private.coffee/api/interpreter")

# Nazivi objekata OSM-a su na lokalnom jeziku (za tocku C kineski). Redoslijed:
# rucni prijevod -> name:hr -> name:en -> izvorni naziv
prijevodi <- c(
  "北京航空航天大学(学院路校区)" = "Beihang University (kampus Xueyuan Road)",
  "21公寓"   = "studentski dom br. 21",
  "6公寓"    = "studentski dom br. 6",
  "7公寓"    = "studentski dom br. 7",
  "知行南楼" = "zgrada Zhixing (južna)",
  "知行北楼" = "zgrada Zhixing (sjeverna)",
  "东区食堂" = "menza istočnog dijela kampusa"
)
naziv_objekta <- function(t) {
  if (!is.null(t$name) && t$name %in% names(prijevodi)) return(unname(prijevodi[t$name]))
  for (k in c("name:hr", "name:en", "name")) if (!is.null(t[[k]])) return(t[[k]])
  NA_character_
}

overpass <- function(datoteka, upit) {
  if (!file.exists(datoteka)) {
    for (pokusaj in 1:3) for (url in posluzitelji_overpass) {
      odg <- tryCatch(POST(url, body = list(data = upit), encode = "form", UA, timeout(120)),
                      error = function(e) NULL)
      if (!is.null(odg) && status_code(odg) == 200) {
        writeLines(content(odg, as = "text", encoding = "UTF-8"), datoteka, useBytes = TRUE)
        Sys.sleep(5)
        return(fromJSON(datoteka, simplifyVector = FALSE))
      }
      Sys.sleep(10 * pokusaj)   # preopterecen posluzitelj / HTTP 429: pricekaj
    }
    warning("Overpass nije dostupan: ", datoteka)
    return(list(elements = list()))
  }
  fromJSON(datoteka, simplifyVector = FALSE)
}

# povrsine (ways/relations) unutar kojih lezi tocka
overpass_is_in <- function(oznaka, lat, lon) {
  overpass(file.path(dir_overpass, sprintf("%s_is_in.json", oznaka)),
           sprintf(paste0("[out:json][timeout:60];is_in(%.7f,%.7f)->.a;",
                          "(way(pivot.a);relation(pivot.a););out tags;"), lat, lon))
}

# imenovane znamenitosti (gradevine, povijesni objekti, ...) u krugu od 60 m
overpass_okolica <- function(oznaka, lat, lon, r = 60) {
  filtri <- c("[building]", "[historic]", "[tourism]",
              "[amenity~\"university|place_of_worship|theatre|townhall\"]")
  dijelovi <- sprintf("nwr(around:%d,%.7f,%.7f)[name]%s;", r, lat, lon, filtri)
  ov <- overpass(file.path(dir_overpass, sprintf("%s_okolica.json", oznaka)),
                 paste0("[out:json][timeout:60];(", paste(dijelovi, collapse = ""),
                        ");out tags center;"))
  if (length(ov$elements) == 0) return(NA_character_)
  z <- do.call(rbind, lapply(ov$elements, function(e) {
    xy <- if (!is.null(e$center)) e$center else e[c("lat", "lon")]
    t <- e$tags
    vrsta <- c(t$historic, t$memorial, t$tourism, t$amenity, t$building)[1]
    if (identical(vrsta, "yes")) vrsta <- "building"   # building=yes: zgrada bez vrste
    data.frame(naziv = sprintf("%s [%s]", naziv_objekta(t), vrsta),
               d = spDists(matrix(c(lon, lat), 1), matrix(c(xy$lon, xy$lat), 1),
                           longlat = TRUE)[1, 1] * 1000)
  }))
  z <- z[z$d <= r, ]                  # sredista dugackih relacija mogu biti daleko
  z <- head(z[order(z$d), ], 3)
  if (nrow(z) == 0) NA_character_ else paste(sprintf("%s %.0f m", z$naziv, z$d), collapse = "; ")
}

# Iz odgovora izdvajaju se imenovani objekti koji nisu administrativne i
# slicne granice (te su vec sadrzane u adresi iz Nominatima)
imenovane_povrsine <- function(ov) {
  nazivi <- vapply(ov$elements, function(e) {
    t <- e$tags
    if (is.null(t$name) || !is.null(t$boundary) || !is.null(t$place)) return(NA_character_)
    vrsta <- c(t$amenity, t$building, t$leisure, t$tourism, t$historic, t$landuse)[1]
    sprintf("%s [%s]", naziv_objekta(t), if (is.null(vrsta)) "?" else vrsta)
  }, character(1))
  nazivi <- nazivi[!is.na(nazivi)]
  if (length(nazivi) == 0) NA_character_ else paste(nazivi, collapse = "; ")
}

polje <- function(x, ime) if (!is.null(x[[ime]]) && nzchar(x[[ime]])) x[[ime]] else NA_character_
prvo_dostupno <- function(x, imena) {
  for (i in imena) if (!is.null(x[[i]])) return(x[[i]])
  NA_character_
}

rezultati <- do.call(rbind, lapply(seq_len(nrow(tocke)), function(i) {
  r <- nominatim_reverse(tocke$oznaka[i], tocke$lat[i], tocke$lon[i])
  ov <- overpass_is_in(tocke$oznaka[i], tocke$lat[i], tocke$lon[i])
  a <- r$address
  # udaljenost zadane tocke od tocke objekta koji je vratio Nominatim [m]
  d <- spDists(matrix(c(tocke$lon[i], tocke$lat[i]), 1),
               matrix(as.numeric(c(r$lon, r$lat)), 1), longlat = TRUE) * 1000
  data.frame(
    oznaka       = tocke$oznaka[i],
    lat          = tocke$lat[i],
    lon          = tocke$lon[i],
    objekt       = polje(r, "name"),
    kategorija   = paste(polje(r, "category"), polje(r, "type"), sep = "/"),
    udaljenost_m = round(d[1, 1], 1),
    unutar       = imenovane_povrsine(ov),
    znamenitosti_60m = overpass_okolica(tocke$oznaka[i], tocke$lat[i], tocke$lon[i]),
    naselje      = prvo_dostupno(a, c("city", "town", "village", "municipality", "hamlet")),
    regija       = prvo_dostupno(a, c("county", "state_district", "state")),
    drzava       = polje(a, "country"),
    adresa       = polje(r, "display_name"),
    osm          = paste(polje(r, "osm_type"), polje(r, "osm_id")),
    wikidata     = polje(r$extratags, "wikidata"),
    stringsAsFactors = FALSE
  )
}))

print(rezultati[, c("oznaka", "objekt", "kategorija", "udaljenost_m", "naselje", "drzava")],
      right = FALSE)
cat("\nImenovane povrsine koje sadrze tocku (Overpass is_in):\n")
for (i in seq_len(nrow(rezultati))) cat(" ", rezultati$oznaka[i], ":", rezultati$unutar[i], "\n")
cat("\nNajblize imenovane znamenitosti u krugu od 60 m (Overpass around):\n")
for (i in seq_len(nrow(rezultati))) cat(" ", rezultati$oznaka[i], ":", rezultati$znamenitosti_60m[i], "\n")
nelatinicni <- grepl("[　-鿿]", as.matrix(rezultati))
if (any(nelatinicni)) warning("Neprevedeni nazivi (dopuniti 'prijevodi'): ",
                              paste(unique(as.matrix(rezultati)[nelatinicni]), collapse = " | "))
write.csv(rezultati, "DZ2_6_2_nominatim.csv", row.names = FALSE, fileEncoding = "UTF-8")

# --- Karta: polozaj tocaka A-F -----------------------------------------------
svijet <- getMap(resolution = "low")
oznake <- sprintf("%s: %s", rezultati$oznaka,
                  ifelse(is.na(rezultati$naselje), rezultati$drzava,
                         paste0(rezultati$naselje, ", ", rezultati$drzava)))

png("DZ2_6_2_karta.png", width = 2400, height = 1350, res = 200)
par(mar = c(2.5, 2.5, 3, 1))
plot(svijet, col = "#eeeeee", border = "grey60", bg = "#d6eaf8",
     xlim = c(-150, 150), ylim = c(-10, 70))
abline(v = seq(-180, 180, 30), h = seq(-90, 90, 30), col = adjustcolor("grey40", 0.3), lty = 3)
axis(1, at = seq(-150, 150, 30), cex.axis = 0.8)
axis(2, at = seq(0, 60, 30), las = 1, cex.axis = 0.8)
box()
points(rezultati$lon, rezultati$lat, pch = 21, bg = "red", cex = 1.6, lwd = 1.2)
# A i F (Hrvatska) su vrlo blizu; oznake se razmicu
poz <- c(A = 1, B = 3, C = 4, D = 4, E = 2, F = 3)
text(rezultati$lon, rezultati$lat, labels = rezultati$oznaka, pos = poz[rezultati$oznaka],
     font = 2, cex = 0.95)
legend("bottomleft", legend = oznake, bty = "o", bg = "white", cex = 0.8,
       title = "Obrnuto geokodiranje (OSM Nominatim)")
title(main = "Zadatak 6.2 - položaj zadanih koordinata A-F")
dev.off()
