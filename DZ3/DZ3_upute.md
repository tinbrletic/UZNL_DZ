# DZ3 – postupak (ne predaje se)

Sve što ovisi o podacima (brojke, slike, interpretacija, zaključak) izvještaj
`DZ3_izvjestaj.Rmd` generira sam iz `.pos` datoteke. Ručno treba napraviti samo korake 1–3.

## 1. Prikupljanje opažanja (≥ 2 h, javno mjesto kod RiTeh-a)

- Android: *Postavke za razvojne programere → Force full GNSS measurements* = **uključeno**
  (bez toga telefon gasi praćenje između epoha, pa pseudoudaljenosti imaju prekide).
- Geo++ RINEX Logger: interval 1 s, RINEX 3.x, uključen GPS (ostali sustavi ne smetaju).
- Telefon mirno na otvorenom, zaslonom prema gore, što dalje od zidova zgrade (višestazno prostiranje).
- Isključiti optimizaciju baterije za aplikaciju i spojiti powerbank; aplikacija neka ostane otvorena.
- Logirati **barem 2 h 10 min** (rub vremena: prve minute bez efemerida i završetak).

## 2. Navigacijska poruka (brdc, CDDIS)

- Dan u godini (gnsscalendar.com): 28. 10. 2026. = **301**, 29. 10. 2026. = **302**.
- `https://cddis.nasa.gov/archive/gnss/data/daily/2026/DDD/26n/brdcDDD0.26n.gz`
  (prijava: NASA Earthdata, besplatna). Raspakirati (.gz, npr. 7-Zip) → `brdcDDD0.26n`.
- Dnevna brdc datoteka nastaje tek **nakon završetka dana (UTC)**. Ako su opažanja s istog dana,
  ona još ne postoji; tada uzeti kumulativnu satnu datoteku
  `https://cddis.nasa.gov/archive/gnss/data/hourly/2026/DDD/hourDDD0.26n.gz`
  i u izvještaju to navesti.

## 3. RTKPOST (RTKLIB 2.4.3, Windows)

1. *RINEX OBS*: `.26o` datoteka iz telefona; *RINEX NAV*: `brdcDDD0.26n`.
2. *Options… → Load* → `DZ3_rtkpost.conf` → OK (Single, L1, GPS, elev. 15°, brdc iono, Saastamoinen, Lat/Lon/Height).
3. *Execute* → nastaje `.pos` datoteka. Kopirati je u direktorij `DZ3` (samo jedna `.pos` datoteka u direktoriju).
4. Brza provjera: u `.pos` stupac Q mora biti 5 (single); ako je prazno, NAV datoteka nije za isti dan.

## 4. Izvještaj (R + RStudio)

1. U `DZ3_izvjestaj.Rmd` u zaglavlju (`params`) upisati model telefona, naziv RINEX i brdc datoteke.
2. Neobavezno, ali bolje: ako je položaj točke poznat (npr. Geoportal DGU), u `DZ3.R` postaviti
   `referenca <- "poznat"` i `ref_poznat` (WGS84, **elipsoidna** visina = ortometrijska + ≈ 46 m).
   Inače se kao referenca koristi medijan rješenja i izvještaj to sam navodi.
3. RStudio → *Knit* (ili `rmarkdown::render("DZ3_izvjestaj.Rmd")`) → `DZ3_izvjestaj.html`.
   Potrebne knjižnice: `rmarkdown`, `knitr` (analiza koristi samo osnovni R).
4. PDF (neobavezno): otvoriti HTML u pregledniku → Ispis → Spremi kao PDF.
5. **Pročitati poglavlja 4 i 5** – tekst je generiran pravilima iz brojeva; prilagoditi ako nešto ne odgovara.

## 5. Paket za predaju (PowerShell, u direktoriju DZ3)

```powershell
Compress-Archive -Force -DestinationPath DZ3_Tin_Brletic.zip -Path DZ3_izvjestaj.html, DZ3_izvjestaj.Rmd, DZ3.R, DZ3_stil.css, DZ3_rtkpost.conf, *.26o, brdc*.26n, DZ3_pogreske.csv, DZ3_statistika.csv, DZ3_usluge.csv, DZ3_*.png
```

## Što provjeriti prije slanja

- Granice usluga (Tablica 3) potvrditi u izvješćima EUSPA UNR i po želji dodati broj stranice u `usluge$izvor` u `DZ3.R`
  (vrijednosti potječu iz IMO A.1046(27), Delegirane uredbe (EU) 2017/79 i ICAO Annex 10, na koje se EUSPA poziva).
- `.pos` datoteka sadrži stvarne koordinate – ne prilaže se; `DZ3_pogreske.csv` sadrži samo pogreške.
