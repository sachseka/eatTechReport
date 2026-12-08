# eatTechReport

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="man/figures/logo-dark.png">
  <img src="man/figures/logo-light.png" alt="eatTechReport-Logo: Schreibmaschine mit Berichtseite" align="right" width="160">
</picture>

<!-- badges: start -->
[![R-CMD-check](https://github.com/sachseka/eatTechReport/actions/workflows/R-CMD-check.yaml/badge.svg?branch=main)](https://github.com/sachseka/eatTechReport/actions/workflows/R-CMD-check.yaml)
[![Codecov test coverage](https://codecov.io/gh/sachseka/eatTechReport/graph/badge.svg)](https://app.codecov.io/gh/sachseka/eatTechReport)
[![pkgdown](https://github.com/sachseka/eatTechReport/actions/workflows/pkgdown.yaml/badge.svg?branch=main)](https://github.com/sachseka/eatTechReport/actions/workflows/pkgdown.yaml)
<!-- badges: end -->

eatTechReport erzeugt **vollständige Technische Berichte für VERA-3 bis zum
Literaturverzeichnis** aus vorhandenen Auswertungsergebnissen und redigierbaren
Quarto-Textbausteinen. Die Berichte umfassen Testdesign, Stichprobe und Kompetenz
in der Pilotierung, die Haupttest-Auswahl und Module, Itemkennwerte und Hinweise
zur Auswertung. Für die Word-Ausgabe ist die Corporate-Vorlage im Paket enthalten.

## Installation und erstes Beispiel

```r
install.packages("remotes")  # bei Bedarf
remotes::install_github("sachseka/eatTechReport", dependencies = NA)

library(eatTechReport)
demo <- example_report(seed = 42)
kennzahlen <- summarise_report_input(demo)
kennzahlen$descriptives
```

In einem lokalen Checkout kannst du `remotes::install_local(".", dependencies = NA)`
verwenden. `example_report()` erzeugt vollständig simulierte Eingaben.

Zum Befüllen mit eigenen Daten enthält das Paket je ein vollständiges simuliertes
Berichtsobjekt für Deutsch und Mathematik. Die Vignette zeigt den Aufbau der
Eingaben und den Weg zum Word-Bericht. [Realdaten anbinden](vignettes/realdaten.qmd)

Argumente und Rückgabewerte stehen in der
[Funktionsreferenz](https://sachseka.github.io/eatTechReport/reference/).


## Dokumentation und Entwicklung

GitHub Actions prüft das Paket auf Windows, macOS und Linux sowie mit R-release,
R-devel und R-oldrel-1. Ein eigener Workflow misst die R-Testabdeckung mit `covr`
und übermittelt den Bericht an Codecov. Die Tests verwenden ausschließlich
synthetische Daten und Word-XML-Beispiele; Microsoft Word ist keine
Voraussetzung für diese Prüfungen.

Codecov ist für das öffentliche Repository eingerichtet. Der Upload verwendet
[OIDC-Authentifizierung](https://github.com/codecov/codecov-action#using-oidc)
und benötigt kein zusätzliches Upload-Secret. Für ein neues Repository muss
die [Codecov-GitHub-App](https://docs.codecov.com/docs/quick-start) zunächst
Zugriff erhalten.
Die [App-Konfiguration](https://github.com/apps/codecov/installations/select_target)
erlaubt unter **Only select repositories** eine Freigabe nur für dieses
Repository. Ein Repository-Secret ersetzt diese App-Freigabe nicht; auch nach
einem erfolgreichen Upload kann Codecov auf die noch fehlende App hinweisen.

Die tatsächliche Word-Automation und die visuelle Kontrolle der Corporate-Ausgabe
werden zusätzlich lokal geprüft. Eine hohe R-Testabdeckung ersetzt diese
Integrationsprüfung nicht.

Die Website wird mit pkgdown ab Version 2.1.0 und Quarto ab Version 1.5
lokal aus synthetischen Beispielen erzeugt:

```r
# Falls noch nicht vorhanden:
install.packages("pkgdown")
pkgdown::build_site(preview = FALSE)
```

Das Ausgabeziel ist `_pkgdown/`. Interne Arbeitsunterlagen werden im von Git
ausgeschlossenen Projektordner `lokal/planung/` gepflegt.
Website-Beispiele greifen nicht auf private Dateien oder reale Daten zu.
Dieser lokale Website-Build veröffentlicht nichts. Der GitHub-Workflow
`pkgdown.yaml` baut und prüft die Website bei Pull Requests. Ein erfolgreicher
Lauf auf `main` veröffentlicht sie über GitHub Pages. Dafür ist in den
Repository-Einstellungen **Pages → Build and deployment → GitHub Actions**
erforderlich. Der Workflow nutzt die bereits freigegebenen Actions und die
GitHub-Pages-API; zusätzliche Secrets werden nicht benötigt. Die Badges zeigen
den Stand von `main`. Private Originalberichte und lokale Renderablagen werden
auch dabei nicht verwendet.

Unter Windows außerhalb von RStudio benötigt R gegebenenfalls den Pfad zum
mit Quarto gelieferten Pandoc. Liegen Projekt und temporärer Ordner auf
unterschiedlichen Laufwerken, kann Quarto außerdem einen ungültigen
Ausgabepfad bilden. Für diesen Fall im Projektordner in PowerShell ausführen:

```powershell
$quartoBin = Split-Path (Get-Command quarto).Source
$env:RSTUDIO_PANDOC = Join-Path $quartoBin 'tools'
$pkgdownTemp = Join-Path (Get-Location) 'lokal/pkgdown-tmp'
New-Item -ItemType Directory -Path $pkgdownTemp -Force | Out-Null
$env:TMPDIR = $pkgdownTemp
$env:TMP = $pkgdownTemp
$env:TEMP = $pkgdownTemp
Rscript --vanilla -e "pkgdown::build_site(preview = FALSE)"
```

Die Einstellungen gelten nur für diese PowerShell-Sitzung und ihre
Unterprozesse. Das Paket muss vor dem Website-Build installiert sein. Falls
R bereits eine ungültige `C.UTF-8`-Ländereinstellung meldet, kann in der hier
geprüften deutschen Windows-Umgebung zusätzlich vor dem R-Aufruf
`$env:LC_ALL = 'German_Germany.utf8'` gesetzt werden.

Die historischen Quarto-Berichte gehören nicht zur neuen Paket-API.
[Logo-Varianten und Herkunft](design/README.md) sind separat dokumentiert.
