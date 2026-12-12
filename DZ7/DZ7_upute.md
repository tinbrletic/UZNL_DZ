# DZ7 – postupak (ne predaje se)

Zadatak (LV19): temperatura mora u 13:00 (DHMZ) za dan po izboru, koordinate postaja iz OSM Nominatim, rasterska mreža od
80 000 točaka u obalnom području RH, kriging te prikaz prognoze, prostorne varijance i 95 %-tnog područja pouzdanosti;
rok 11. 12. 2026. u 23:59 CET.

## 1. Skripta

- `DZ7.R` čita tablicu *Temperatura mora* za 10. 12. 2026. iz kopije stranice DHMZ-a u arhivi Internet Archive
  (`podaci/dhmz_temperatura_mora_2026-12-10.html`; stranica DHMZ-a prikazuje samo tekući dan), geokodira postaje uslugom
  Nominatim (odgovori u `podaci/nominatim/`; za nove upite obrisati datoteke) i sprema `DZ7_postaje.csv`.
- Iz CSV-a računa univerzalni kriging (trend `T13 ~ X + Y`, sferični variogram) na mreži od ~80 000 točaka u moru do
  12 NM od obale (obris kopna: GADM 4.1, `podaci/gadm/`) i sprema `DZ7_model.csv` i `DZ7_kriging.png`.
- Drugi dan: promijeniti `datum` i `url_arhiva` (vremenska oznaka snimke na web.archive.org) ili, za tekući dan nakon
  13 h, `url_arhiva <- url_dhmz`. Traje oko 30 s.

## 2. Izvještaj (R 4.6.2 + Word) – izgled kao DZ1

```powershell
$env:RSTUDIO_PANDOC = "$env:LOCALAPPDATA\Pandoc"
& "$env:LOCALAPPDATA\Programs\R\R-4.6.2\bin\Rscript.exe" -e "rmarkdown::render('DZ7_izvjestaj.Rmd')"   # -> DZ7_izvjestaj.docx (pokreće i DZ7.R)
powershell -NoProfile -ExecutionPolicy Bypass -File DZ7_pdf.ps1                                         # oblikovanje kao DZ1 -> DZ7_izvjestaj.pdf
```

`DZ7_pdf.ps1` mijenja .docx, pa uvijek prvo ponovno pokrenuti `render`.

## 3. Paket za predaju (PowerShell, u direktoriju DZ7)

```powershell
Compress-Archive -Force -DestinationPath DZ7_Tin_Brletic.zip -Path DZ7_izvjestaj.pdf, DZ7.R, DZ7_postaje.csv, DZ7_model.csv, DZ7_kriging.png
```
