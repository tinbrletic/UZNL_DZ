# DZ6: oblikovanje izvjestaja DZ6_izvjestaj.docx (iz RMarkdowna) kao DZ1 i izvoz u PDF (Microsoft Word)
# Upotreba (u direktoriju DZ6):  powershell -NoProfile -ExecutionPolicy Bypass -File DZ6_pdf.ps1
param([string]$Docx = (Join-Path $PSScriptRoot 'DZ6_izvjestaj.docx'))
$ErrorActionPreference = 'Stop'
$Docx = (Resolve-Path $Docx).Path
$pdf = [IO.Path]::ChangeExtension($Docx, '.pdf')

# Kod u tekstu: pandoc ga oznacava stilom 'VerbatimChar', kojeg predlozak DZ1 nema, pa bi ga Word
# zanemario. Stil se dodaje u word/styles.xml prije otvaranja u Wordu (Consolas 10 pt, kao DZ1).
Add-Type -AssemblyName System.IO.Compression, System.IO.Compression.FileSystem
$zip = [IO.Compression.ZipFile]::Open($Docx, 'Update')
try {
  $e = $zip.GetEntry('word/styles.xml')
  $rd = New-Object IO.StreamReader($e.Open()); $xml = $rd.ReadToEnd(); $rd.Close()
  if ($xml -notmatch 'w:styleId="VerbatimChar"') {
    $stil = '<w:style w:type="character" w:customStyle="1" w:styleId="VerbatimChar"><w:name w:val="Verbatim Char"/>' +
      '<w:rPr><w:rFonts w:ascii="Consolas" w:hAnsi="Consolas" w:cs="Consolas"/><w:sz w:val="20"/></w:rPr></w:style>'
    $xml = $xml.Replace('</w:styles>', "$stil</w:styles>")
    $e.Delete(); $n = $zip.CreateEntry('word/styles.xml')
    $wr = New-Object IO.StreamWriter($n.Open(), (New-Object Text.UTF8Encoding($false))); $wr.Write($xml); $wr.Close()
  }
}
finally { $zip.Dispose() }

function Boja([string]$hex) {   # RRGGBB -> Word BGR
  [Convert]::ToInt32($hex.Substring(0, 2), 16) + 256 * [Convert]::ToInt32($hex.Substring(2, 2), 16) +
    65536 * [Convert]::ToInt32($hex.Substring(4, 2), 16)
}

$w = New-Object -ComObject Word.Application
$w.Visible = $false; $w.DisplayAlerts = 0
try {
  $d = $w.Documents.Open($Docx)
  function Stil([string]$ime) { try { $d.Styles.Item($ime) } catch { $null } }
  function Oblikuj([string]$ime, $poravnanje, $prije, $poslije, $vel, $bold, $boja, $ital) {
    $s = Stil $ime; if (-not $s) { return }
    $pf = $s.ParagraphFormat
    if ($null -ne $poravnanje) { $pf.Alignment = $poravnanje }   # 0 lijevo, 1 sredina, 3 obostrano
    if ($null -ne $prije) { $pf.SpaceBefore = $prije }
    if ($null -ne $poslije) { $pf.SpaceAfter = $poslije }
    if ($null -ne $vel) { $s.Font.Size = $vel }
    if ($null -ne $bold) { $s.Font.Bold = $bold }
    if ($null -ne $boja) { $s.Font.Color = Boja $boja }
    if ($null -ne $ital) { $s.Font.Italic = $ital }
  }

  # Naslovni blok
  Oblikuj 'DZ Ustanova'  1 0 2  11 $true  '1F3864' $null
  Oblikuj 'DZ Kolegij'   1 0 18 11 $false '1F3864' $null
  Oblikuj 'DZ Naslov'    1 0 6  20 $true  '000000' $null
  Oblikuj 'DZ Podnaslov' 1 0 18 13 $false '404040' $null
  Oblikuj 'DZ Podaci'    1 0 2  11 $null  $null    $null
  Oblikuj 'DZ Datum'     1 0 18 11 $null  $null    $null
  Oblikuj 'DZ Crta'      0 0 12 4  $null  $null    $null
  $crta = Stil 'DZ Crta'
  if ($crta) {
    $b = $crta.ParagraphFormat.Borders.Item(-3)   # donji rub
    $b.LineStyle = 1; $b.LineWidth = 8; $b.Color = Boja '1F3864'
  }

  # Odlomci stila Normal (pandoc ovdje sve pise kao Normal): tekst, popisi, slike i opisi (kao DZ1)
  $nakonTablice = $false
  foreach ($p in $d.Paragraphs) {
    if ($p.Range.Information(12)) { $nakonTablice = $true; continue }   # unutar tablice
    if ($p.Style.NameLocal -ne 'Normal') { $nakonTablice = $false; continue }
    $pf = $p.Format; $tekst = $p.Range.Text
    $poTablici = $nakonTablice; $nakonTablice = $false
    $pf.SpaceBefore = $(if ($poTablici) { 8 } else { 0 })
    $pf.LineSpacingRule = 5; $pf.LineSpacing = 13.8   # prored 1,15
    if ($p.Range.InlineShapes.Count -gt 0) {                  # slika (iza tablice s vecim razmakom)
      $pf.Alignment = 1; $pf.SpaceBefore = $(if ($poTablici) { 14 } else { 6 }); $pf.SpaceAfter = 2; $pf.KeepWithNext = $true
      $pf.LineSpacingRule = 0
    } elseif ($tekst -match '^Slika \d') {                     # opis slike
      $pf.Alignment = 1; $pf.SpaceAfter = 12; $p.Range.Font.Italic = $true; $p.Range.Font.Size = 10
    } elseif ($tekst -match '^Tablica \d') {                   # opis tablice
      $pf.Alignment = 0; $pf.SpaceBefore = 6; $pf.SpaceAfter = 3; $pf.KeepWithNext = $true
      $p.Range.Font.Italic = $true; $p.Range.Font.Size = 10
    } elseif ($p.Range.ListFormat.ListType -ne 0) {           # popis
      $pf.Alignment = 0; $pf.SpaceAfter = 3
    } else {                                                   # tekst
      $pf.Alignment = 3; $pf.SpaceAfter = 6
    }
  }

  # Tablice (kao DZ1: mreza 999999, zaglavlje DCE6F1, 9,5 pt)
  foreach ($t in $d.Tables) {
    foreach ($rub in -1, -2, -3, -4, -5, -6) {
      $x = $t.Borders.Item($rub); $x.LineStyle = 1; $x.LineWidth = 4; $x.Color = Boja '999999'
    }
    $t.Range.Font.Size = 9.5
    $t.Range.ParagraphFormat.SpaceBefore = 0; $t.Range.ParagraphFormat.SpaceAfter = 0
    $t.TopPadding = 2.5; $t.BottomPadding = 2.5; $t.LeftPadding = 4.5; $t.RightPadding = 4.5
    $zaglavlje = $t.Rows.Item(1)
    $zaglavlje.Shading.BackgroundPatternColor = Boja 'DCE6F1'
    $zaglavlje.Range.Font.Bold = $true
    $zaglavlje.HeadingFormat = -1
    $t.Range.ParagraphFormat.Alignment = 0; $t.Range.ParagraphFormat.LineSpacingRule = 0
    $t.Rows.AllowBreakAcrossPages = 0
    $t.AutoFitBehavior(1)                            # sirina stupaca prema sadrzaju ...
    $t.PreferredWidthType = 2; $t.PreferredWidth = 100   # ... na punu sirinu teksta
    for ($i = 1; $i -lt $t.Rows.Count; $i++) {       # tablica ostaje na jednoj stranici
      $t.Rows.Item($i).Range.ParagraphFormat.KeepWithNext = $true
    }
  }

  # Podnozje predloska (DZ1) -> Domaca zadaca 6
  $c = [char]0x0107
  $stari = "Doma${c}a zada${c}a 1"; $novi = "Doma${c}a zada${c}a 6"
  foreach ($sec in $d.Sections) {
    foreach ($i in 1..3) {
      $r = $sec.Footers.Item($i).Range
      $null = $r.Find.Execute($stari, $false, $false, $false, $false, $false, $true, 0, $false, $novi, 2)
    }
  }

  $d.Save()
  $d.ExportAsFixedFormat($pdf, 17)   # 17 = PDF
  $d.Close(0)
  Write-Output "PDF: $pdf"
}
finally {
  $w.Quit()
  [void][Runtime.InteropServices.Marshal]::ReleaseComObject($w)
}
