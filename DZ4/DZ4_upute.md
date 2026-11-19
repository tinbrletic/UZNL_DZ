# DZ4 – postupak (ne predaje se)

Zadatak (LV14): interaktivni prikaz otoka po izboru i barem pet naselja (tmap, OpenTopoMap); rok 20. 11. 2026. u 23:59 CET.
Odabrano: otok Pag; sjedišta sve 4 jedinice lokalne samouprave (Novalja, Kolan, Pag, Povljana) i Lun.

## 1. Skripta i karta

- `DZ4.R` geokodira otok i naselja uslugom OSM Nominatim (odgovori u `podaci/nominatim/`; za nove upite obrisati datoteke),
  sprema `DZ4_karta_Pag.html` (samostalni HTML, treba pandoc), `DZ4_naselja.csv` i snimku `DZ4_karta_Pag.png` (webshot2 + Chrome).

## 2. Izvještaj (R 4.6.1 + Word) – izgled kao DZ1

```powershell
$env:RSTUDIO_PANDOC = "$env:LOCALAPPDATA\Pandoc"
& "$env:LOCALAPPDATA\Programs\R\R-4.6.1\bin\Rscript.exe" -e "rmarkdown::render('DZ4_izvjestaj.Rmd')"   # -> DZ4_izvjestaj.docx (pokreće i DZ4.R)
pwsh -File DZ4_pdf.ps1                                                                                  # oblikovanje kao DZ1 -> DZ4_izvjestaj.pdf
```

`DZ4_pdf.ps1` mijenja .docx, pa uvijek prvo ponovno pokrenuti `render`.

## 3. Paket za predaju (PowerShell, u direktoriju DZ4)

```powershell
Compress-Archive -Force -DestinationPath DZ4_Tin_Brletic.zip -Path DZ4_izvjestaj.pdf, DZ4.R, DZ4_karta_Pag.html, DZ4_karta_Pag.png, DZ4_naselja.csv
```
