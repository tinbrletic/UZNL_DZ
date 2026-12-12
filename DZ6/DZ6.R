# =============================================================================
# Usluge zasnovane na lokaciji - Domaca zadaca 6 (LV18)
# Tehnicki fakultet Sveucilista u Rijeci
#
# Zadatak: Prikladno promijeniti R skriptu s vjezbi (racunalni vid, izdvajanje
# obiljezja, knjiznica pliman) za analizu vlastite digitalne fotografije.
#
# Fotografija DZ6_fotografija.jpg: cetiri predmeta (Rubikova kocka 2x2, drvena
# olovka, tehnicka olovka i skare) na listu papira A4 (210 x 297 mm).
#
# Promjene u odnosu na skriptu s vjezbi:
#  - list A4 sluzi kao mjerilo: iz njegovih rubova racuna se velicina piksela
#    [mm/px], pa se obiljezja izrazavaju u mm i cm2;
#  - slika se obrezuje na papir i smanjuje na 50 % (brza obrada);
#  - neravnomjerno osvjetljenje papira (topla sjena gore desno) uklanja se
#    dijeljenjem s procijenjenom pozadinom (polinom 3. stupnja u x i y,
#    prilagoden samo na pikselima papira);
#  - predmeti se izdvajaju prema udaljenosti boje od bijele podloge; uske
#    supljine (bijelo tijelo tehnicke olovke, procjepi) popunjavaju se, a siroke
#    (otvori za prste na skarama) ostaju;
#  - analyze_objects() i plot_contour() iz knjiznice pliman primjenjuju se na
#    tako dobivenu binarnu sliku (watershed iskljucen: predmeti se ne dodiruju).
#
# Rezultati (u radnom direktoriju):
#   DZ6_obiljezja.csv - geometrijska obiljezja predmeta (pliman, u mm)
#   DZ6_analiza.png   - fotografija s konturama, korigirana slika i maska
# =============================================================================

rm(list = ls())

# --- Radni direktorij --------------------------------------------------------
# Alternativa, kao na vjezbama: setwd('G:\\Usluge zasnovane na lokaciji\\DZ6\\')
skripta <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
if (length(skripta) == 1) {
  setwd(dirname(normalizePath(skripta)))
} else if (!is.null(sys.frame(1)$ofile)) {
  setwd(dirname(normalizePath(sys.frame(1)$ofile)))
}

# --- Knjiznice ---------------------------------------------------------------
# install.packages("pliman"); BiocManager::install("EBImage")   # pliman treba EBImage
suppressPackageStartupMessages({
  library(pliman)    # image_import(), analyze_objects(), plot_contour()
  library(EBImage)   # morfoloske operacije nad binarnom slikom
})
if (!interactive()) pdf(NULL)   # bez datoteke Rplots.pdf kod Rscript poziva

# --- 1. Ucitavanje fotografije ------------------------------------------------
img0 <- image_import("DZ6_fotografija.jpg")
a0 <- imageData(img0)                              # [x, y, RGB], vrijednosti 0-1
W <- dim(a0)[1]; H <- dim(a0)[2]

# --- 2. Mjerilo iz lista A4 -----------------------------------------------------
# Rub papira je najveci skok svjetline (papir -> stol) u vanjskom pojasu slike;
# trazi se u vise redaka i stupaca, a uzima se medijan.
svjetlina <- (a0[, , 1] + a0[, , 2] + a0[, , 3]) / 3
skok <- function(v, od, do) {
  g <- diff(stats::filter(v, rep(1 / 9, 9), sides = 2))
  i <- od:do
  i[which.max(abs(g[i]))]
}
redci   <- round(H * c(0.25, 0.4, 0.55, 0.7, 0.85))
stupci  <- round(W * c(0.15, 0.35, 0.55, 0.75))
lijevo  <- sapply(redci, function(y) skok(svjetlina[, y], 10, round(0.12 * W)))
desno   <- sapply(redci, function(y) skok(svjetlina[, y], round(0.88 * W), W - 10))
gore    <- sapply(stupci, function(x) skok(svjetlina[x, ], 10, round(0.08 * H)))
dolje   <- sapply(stupci, function(x) skok(svjetlina[x, ], round(0.92 * H), H - 10))
sirina_px <- median(desno - lijevo)
visina_px <- median(dolje - gore)
mm_px_sirina <- 210 / sirina_px                    # mjerilo iz sirine A4
mm_px_visina <- 297 / visina_px                    # mjerilo iz visine A4
mm_px0 <- mean(c(mm_px_sirina, mm_px_visina))

# --- 3. Obrezivanje na papir i smanjenje na 50 % -------------------------------
# odmak od ruba papira [px]: lijevo, desno i gore 25 px od unutarnjeg ruba (papir je
# malo zakrenut), a dolje samo 8 px jer drska skara seze gotovo do ruba papira
img <- img0[(max(lijevo) + 25):(min(desno) - 25), (max(gore) + 25):(median(dolje) - 8), ]
dim_obrez <- dim(img)
img <- image_resize(img, rel_size = 50)
mm_px <- mm_px0 * dim_obrez[1] / dim(img)[1]       # velicina piksela smanjene slike
a <- imageData(img); nx <- dim(a)[1]; ny <- dim(a)[2]

# --- 4. Korekcija osvjetljenja (pozadina = polinom 3. stupnja) ------------------
# Pozadina svakog kanala prilagodava se samo na pikselima papira; pikseli
# predmeta (boja daleko od pozadine) iskljucuju se iterativno.
xy <- expand.grid(x = seq_len(nx) / nx, y = seq_len(ny) / ny)
set.seed(2026)
uzorak <- sample(nrow(xy), 30000)
papir <- rep(TRUE, nrow(xy))
pozadina <- a
for (it in 1:10) {
  for (k in 1:3) {
    v <- as.vector(a[, , k])
    i <- uzorak[papir[uzorak]]
    m <- lm(v ~ poly(x, y, degree = 3, raw = TRUE), data = cbind(xy[i, ], v = v[i]))
    pozadina[, , k] <- predict(m, newdata = xy)
  }
  korig <- a / pozadina                            # papir ~ (1, 1, 1)
  udaljenost <- sqrt((1 - korig[, , 1])^2 + (1 - korig[, , 2])^2 + (1 - korig[, , 3])^2)
  papir <- as.vector(udaljenost) < 0.12
}

# --- 5. Segmentacija: binarna maska predmeta ----------------------------------
prag <- 0.2                                        # udaljenost boje od podloge
maska <- Image(udaljenost > prag)
maska <- closing(maska, makeBrush(5, "disc"))      # spaja prekide na rubovima
maska <- opening(maska, makeBrush(3, "disc"))      # uklanja sum
# supljine (pozadina okruzena predmetom): popunjavaju se uze od 10 mm
supljine <- bwlabel(1 - maska)
rubne <- unique(c(supljine[1, ], supljine[nx, ], supljine[, 1], supljine[, ny]))
oblik <- computeFeatures.shape(supljine)
mom <- computeFeatures.moment(supljine)
sirina_supljine <- oblik[, "s.area"] / pmax(mom[, "m.majoraxis"], 1) * mm_px   # srednja sirina [mm]
popuni <- setdiff(which(sirina_supljine < 10), rubne)
maska[as.vector(imageData(supljine)) %in% popuni] <- 1
# uklanjanje malih mrlja (tekst) < 1 cm2 i mrlja uz rub slike (pregib i sjena kuta
# papira) < 5 cm2
oznake <- bwlabel(maska)
rubni <- setdiff(unique(c(oznake[1, ], oznake[nx, ], oznake[, 1], oznake[, ny])), 0)
povrsine <- as.vector(table(factor(imageData(oznake)[imageData(oznake) > 0],
                                   levels = seq_len(max(oznake))))) * mm_px^2   # [mm2]
ukloni <- union(which(povrsine < 100), intersect(rubni, which(povrsine < 500)))
maska[as.vector(imageData(oznake)) %in% ukloni] <- 0

# --- 6. Izdvajanje obiljezja (pliman) -----------------------------------------
# Binarna slika: predmeti crni, pozadina bijela -> indeks B (plavi kanal)
binarna <- Image(array(rep(1 - imageData(maska), 3), c(nx, ny, 3)), colormode = "Color")
obj <- analyze_objects(binarna, index = "B", threshold = 0.5, watershed = FALSE,
                       fill_hull = FALSE, plot = FALSE, verbose = FALSE)
rez <- obj$results
# Duljina i sirina: najmanji opisani pravokutnik (konveksna ljuska konture zakrece se
# od 0 do 90°). pliman 'length'/'width' poravnava predmet prema osi elipse, sto za
# kvadratnu kocku daje proizvoljan smjer (dijagonalu).
mbr <- function(k) {
  k <- k[chull(k), , drop = FALSE]
  r <- sapply(seq(0, 89.5, by = 0.5) * pi / 180, function(t) {
    p <- k %*% matrix(c(cos(t), sin(t), -sin(t), cos(t)), 2)
    c(diff(range(p[, 1])), diff(range(p[, 2])))
  })
  r[, which.min(r[1, ] * r[2, ])]
}
dim_mbr <- t(sapply(obj$contours[as.character(rez$id)], mbr))
rez$duljina <- apply(dim_mbr, 1, max)
rez$sirina  <- apply(dim_mbr, 1, min)
# Nazivi prema obliku: najkompaktniji je kocka, najmanje ispunjen (otvori, konkavnost)
# su skare, a od dva izduzena predmeta uzi je drvena olovka
rez$objekt <- NA_character_
rez$objekt[which.max(rez$circularity_norm)] <- "Rubikova kocka 2x2"
rez$objekt[which.min(rez$solidity)] <- "Škare"
izduzeni <- which(is.na(rez$objekt))
rez$objekt[izduzeni[order(rez$sirina[izduzeni])]] <- c("Drvena olovka", "Tehnička olovka")[seq_along(izduzeni)]

obiljezja <- data.frame(
  id = rez$id, objekt = rez$objekt,
  x_mm = round(rez$x * mm_px, 1), y_mm = round(rez$y * mm_px, 1),
  povrsina_mm2 = round(rez$area * mm_px^2), povrsina_konv_ljuske_mm2 = round(rez$area_ch * mm_px^2),
  opseg_mm = round(rez$perimeter * mm_px, 1), duljina_mm = round(rez$duljina * mm_px, 1),
  sirina_mm = round(rez$sirina * mm_px, 1), omjer_duljina_sirina = round(rez$duljina / rez$sirina, 2),
  cirkularnost_norm = round(rez$circularity_norm, 3), solidnost = round(rez$solidity, 3),
  ekscentricitet = round(rez$eccentricity, 3), izduzenost = round(rez$elongation, 3))
obiljezja <- obiljezja[order(-obiljezja$povrsina_mm2), ]
write.csv(obiljezja, "DZ6_obiljezja.csv", row.names = FALSE, fileEncoding = "UTF-8")

udio_predmeta <- mean(imageData(maska))            # udio povrsine slike pod predmetima
cat(sprintf("Fotografija %d x %d px; A4: %.0f x %.0f px; mjerilo %.4f (sirina) / %.4f (visina) mm/px\n",
            W, H, sirina_px, visina_px, mm_px_sirina, mm_px_visina))
cat("Rubovi papira [px]: lijevo", lijevo, "| desno", desno, "| gore", gore, "| dolje", dolje, "\n")
cat(sprintf("Obrezana i smanjena slika %d x %d px, piksel %.3f mm; popunjeno supljina: %d\n",
            nx, ny, mm_px, length(popuni)))
print(obiljezja, row.names = FALSE)
print(obj$statistics)

# --- 7. Slika: konture na fotografiji, korigirana slika i maska -----------------
png("DZ6_analiza.png", width = 16, height = 7.9, units = "cm", res = 300, type = "cairo")
# EBImage crta sliku preko cijelog polja, pa su naslovi u vanjskoj margini iznad stupaca
par(mfrow = c(1, 3), oma = c(0, 0, 1.3, 0), family = "sans", cex = 0.62)
plot(img)
plot_contour(obj$contours, col = "red", lwd = 1.5)
text(rez$x, rez$y, rez$id, col = "white", font = 2, cex = 1.3)
plot(Image(pmin(pmax(korig, 0), 1), colormode = "Color"))
plot(maska)
text(rez$x, rez$y, rez$id, col = "#f47230", font = 2, cex = 1.3)
mtext(c("a) Fotografija i konture", "b) Korigirano osvjetljenje", "c) Maska predmeta"),
      side = 3, outer = TRUE, line = 0.2, at = c(0.005, 1 / 3 + 0.005, 2 / 3 + 0.005), adj = 0,
      cex = 0.68, col = "#191919")
invisible(dev.off())
