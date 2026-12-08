# DZ5 – postupak (ne predaje se)

Zadatak (LV17): CSV tablica za sve županije (φ i λ središta iz OSM Nominatim, BDP 2015. iz publikacije HGK) i Moranov I
izravno (`moran()`) i Monte Carlo simulacijom (`moran.mc()`); rok 3. 12. 2026. u 23:59 CET.

## 1. Skripta

- `DZ5.R` čita Tablicu 1 iz `podaci/bdp_zupanije_2015.pdf` (pdftools; preuzima se s hgk.hr ako je nema),
  geokodira 21 jedinicu uslugom Nominatim (odgovori u `podaci/nominatim/`; za nove upite obrisati datoteke),
  sprema `DZ5_zupanije.csv`, pa iz njega računa Moranov I (težine 1/d, `mat2listw(style = "B")`) i sprema
  `DZ5_moran.csv` i `DZ5_moran.png` (obris kopna: GADM, `podaci/gadm/`).
- Traje oko 3 minute (100 ponavljanja `moran.mc()` s 9 999 permutacija).

## 2. Izvještaj (R 4.6.1 + Word) – izgled kao DZ1

```powershell
$env:RSTUDIO_PANDOC = "$env:LOCALAPPDATA\Pandoc"
& "$env:LOCALAPPDATA\Programs\R\R-4.6.1\bin\Rscript.exe" -e "rmarkdown::render('DZ5_izvjestaj.Rmd')"   # -> DZ5_izvjestaj.docx (pokreće i DZ5.R)
pwsh -File DZ5_pdf.ps1                                                                                  # oblikovanje kao DZ1 -> DZ5_izvjestaj.pdf
```

`DZ5_pdf.ps1` mijenja .docx, pa uvijek prvo ponovno pokrenuti `render`.

## 3. Paket za predaju (PowerShell, u direktoriju DZ5)

```powershell
Compress-Archive -Force -DestinationPath DZ5_Tin_Brletic.zip -Path DZ5_izvjestaj.pdf, DZ5.R, DZ5_zupanije.csv, DZ5_moran.csv, DZ5_moran.png
```
