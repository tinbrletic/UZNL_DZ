# DZ3 – postupak (ne predaje se)

## Stanje (2. 11. 2026.)

- Sesija 2. 11. 2026. (DOY 306), 07:22–15:24 GPST, telefon (moto g(8) power) mirovao u zatvorenom prostoru uz prozor.
  Satne datoteke GEOP306H…P.26o spojene u `GEOP3060.26o`; izvornici u `podaci/izvorno_306/`.
- Ranije sesije (30. i 31. 10.) uključuju kretanje i nisu korištene (`podaci/`).
- `podaci/` i `*.pos` su u `.gitignore` (stvarne koordinate).

## 1. Navigacijska poruka

- CDDIS traži prijavu; korišteno (bez prijave):
  `https://igs.bkg.bund.de/root_ftp/IGS/BRDC/2026/306/BRDC00WRD_S_20263060000_01D_MN.rnx.gz` (raspakirati).
- Službena IGS dnevna poruka `BRDC00IGS_R_20263060000_01D_MN.rnx.gz` izlazi na istoj adresi nakon završetka dana (UTC);
  za prelazak zamijeniti NAV datoteku u koraku 2 i `params$nav` u Rmd-u.

## 2. RTKPOST (RTKLIB 2.4.3 b34)

- GUI: *RINEX OBS* = `GEOP3060.26o`, *RINEX NAV* = `BRDC00WRD_S_20263060000_01D_MN.rnx`,
  *Options… → Load* → `DZ3_rtkpost.conf` → *Execute* → `GEOP3060.pos` (jedina `.pos` u direktoriju).
- Ili: `rnx2rtkp -k DZ3_rtkpost.conf -o GEOP3060.pos GEOP3060.26o BRDC00WRD_S_20263060000_01D_MN.rnx`

## 3. Izvještaj (R 4.6.1 + Word) – izgled kao DZ1

```powershell
$env:RSTUDIO_PANDOC = "$env:LOCALAPPDATA\Pandoc"
& "$env:LOCALAPPDATA\Programs\R\R-4.6.1\bin\Rscript.exe" -e "rmarkdown::render('DZ3_izvjestaj.Rmd')"   # -> DZ3_izvjestaj.docx (predložak ../DZ1/DZ1_izvjestaj.docx)
pwsh -File DZ3_pdf.ps1                                                                                  # oblikovanje kao DZ1 -> DZ3_izvjestaj.pdf
```

`DZ3_pdf.ps1` mijenja .docx, pa uvijek prvo ponovno pokrenuti `render`.

## 4. Paket za predaju (PowerShell, u direktoriju DZ3)

```powershell
Compress-Archive -Force -DestinationPath DZ3_Tin_Brletic.zip -Path DZ3_izvjestaj.pdf, DZ3.R, DZ3_rtkpost.conf, GEOP3060.26o, BRDC00WRD_S_20263060000_01D_MN.rnx, DZ3_kutijasti.png, DZ3_gustoca.png, DZ3_pogreske.csv, DZ3_statistika.csv, DZ3_usluge.csv
```

`GEOP3060.26o` (traži ga zadatak) otkriva mjesto opažanja; `.pos` i `podaci/` se ne prilažu.
