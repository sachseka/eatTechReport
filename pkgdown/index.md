# eatTechReport

<!-- badges: start -->
[![R-CMD-check](https://github.com/sachseka/eatTechReport/actions/workflows/R-CMD-check.yaml/badge.svg?branch=main)](https://github.com/sachseka/eatTechReport/actions/workflows/R-CMD-check.yaml)
[![Codecov test coverage](https://codecov.io/gh/sachseka/eatTechReport/graph/badge.svg)](https://app.codecov.io/gh/sachseka/eatTechReport)
[![pkgdown](https://github.com/sachseka/eatTechReport/actions/workflows/pkgdown.yaml/badge.svg?branch=main)](https://github.com/sachseka/eatTechReport/actions/workflows/pkgdown.yaml)
<!-- badges: end -->

eatTechReport verbindet vorhandene Auswertungsergebnisse mit redigierbaren
Quarto-Texten für Technische Berichte zu VERA-3.

Der vollständige Word-Bericht umfasst Testdesign, Stichprobe und Kompetenz in
der Pilotierung, Haupttest-Auswahl, Aufgabenmatrix und Stufengrafiken,
Itemkennwerte, Umrechnungsformeln sowie Hinweise zur Auswertung und Rückmeldung.
Die Corporate-Vorlage ist im Paket enthalten.

## Installation

Installiere die Entwicklungsversion aus dem
[GitHub-Repository von eatTechReport](https://github.com/sachseka/eatTechReport).

```r
install.packages("remotes")  # einmalig
remotes::install_github("sachseka/eatTechReport")
```

## Erste Schritte

Die Vignette zeigt, wie du die mitgelieferten Berichtsobjekte für Deutsch und
Mathematik mit eigenen Daten befüllst und als Word-Bericht ausgibst.
[Realdaten anbinden](articles/realdaten.html)

Vollständig simulierte Beispiele erzeugst du mit `example_report()`.
Argumente und Rückgabewerte stehen in der [Funktionsreferenz](reference/index.html).
