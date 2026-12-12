# DZ6 – postupak (ne predaje se)

Zadatak (LV18): prikladno promijeniti R skriptu s vježbi (računalni vid, izdvajanje obilježja, pliman) za analizu vlastite
digitalne fotografije; rezultate, raspravu, zaključak i skriptu predati u izvještaju; rok 11. 12. 2026. u 23:59 CET.

## 1. Skripta

- `DZ6.R` analizira `DZ6_fotografija.jpg` (kocka 2×2, drvena olovka, tehnička olovka i škare na listu A4): mjerilo iz
  rubova lista A4, obrezivanje i smanjenje na 50 %, korekcija osvjetljenja (polinom 3. stupnja), segmentacija prema
  udaljenosti boje od bijele, `analyze_objects()` i `plot_contour()` (pliman) te najmanji opisani pravokutnik.
- Sprema `DZ6_obiljezja.csv` i `DZ6_analiza.png`. Traje oko 1 min.
- pliman treba EBImage: `BiocManager::install("EBImage")`.

## 2. Izvještaj (R 4.6.2 + Word) – izgled kao DZ1

```powershell
$env:RSTUDIO_PANDOC = "$env:LOCALAPPDATA\Pandoc"
& "$env:LOCALAPPDATA\Programs\R\R-4.6.2\bin\Rscript.exe" -e "rmarkdown::render('DZ6_izvjestaj.Rmd')"   # -> DZ6_izvjestaj.docx (pokreće i DZ6.R)
powershell -NoProfile -ExecutionPolicy Bypass -File DZ6_pdf.ps1                                         # oblikovanje kao DZ1 -> DZ6_izvjestaj.pdf
```

`DZ6_pdf.ps1` mijenja .docx, pa uvijek prvo ponovno pokrenuti `render`.

## 3. Paket za predaju (PowerShell, u direktoriju DZ6)

```powershell
Compress-Archive -Force -DestinationPath DZ6_Tin_Brletic.zip -Path DZ6_izvjestaj.pdf, DZ6.R, DZ6_fotografija.jpg, DZ6_obiljezja.csv, DZ6_analiza.png
```
