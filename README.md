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

[Website und Funktionsreferenz](https://sachseka.github.io/eatTechReport/)

eatTechReport erzeugt **vollständige Technische Berichte für VERA-3 bis zum
Literaturverzeichnis** aus vorhandenen Auswertungsergebnissen und redigierbaren
Quarto-Textbausteinen. Die Berichte umfassen Grundlagen, Testdesign,
Stichprobenbeschreibung und Kompetenz der Pilotierungsstichprobe,
Haupttest-Auswahl und Module, Itemkennwerte, Umrechnungsformeln sowie Hinweise
zur Auswertung und Rückmeldung.
Die Word-Ausgabe verwendet die mitgelieferte, freigegebene Corporate-Vorlage.
Die Aufgabenmatrix stellt die Aufgabenfolgen der Module nebeneinander dar.
Die Stufengrafiken folgen den bisherigen Berichten: In Deutsch stehen die
Module einer Skala zusammen; in Mathematik steht das Basismodul separat und
die Ergänzungsmodule werden je Leitidee verglichen. Schmale Balken, kurze
Legenden rechts und dieselben Corporate-Farben werden wiederverwendet.

## Installation und erster Einstieg

Den Entwicklungsstand von GitHub in R installieren:

```r
# Falls noch nicht vorhanden:
install.packages("remotes")
remotes::install_github("sachseka/eatTechReport", dependencies = NA)

library(eatTechReport)
demo <- example_report(
  profile = "v3_de_lesen_zuhoeren",
  seed = 42,
  n_persons = 200,
  n_pv = 15,
  main_year = 2027,
  pilot_year = 2026  # Demoannahme
)

validate_report_input(demo)
kennzahlen <- summarise_report_input(demo)
kennzahlen$design$pool
kennzahlen$sample$characteristics$gender
kennzahlen$descriptives
kennzahlen$percentages
plot_performance(demo, scale_id = "DL")
```

In einem lokalen Checkout stattdessen `remotes::install_local(".", dependencies = NA)`
verwenden. Die folgenden Beispiele arbeiten mit dem installierten Paket.

Zum Befüllen mit eigenen Daten enthält das Paket je ein vollständiges simuliertes
Berichtsobjekt für Deutsch und Mathematik. Im Quellpaket liegen die Dateien
unter `inst/examples`. [Deutsch](inst/examples/bericht-de.rds) · [Mathematik](inst/examples/bericht-ma.rds)

```r
vorlage <- readRDS(system.file(
  "examples", "bericht-de.rds", package = "eatTechReport", mustWork = TRUE
))
```

Für Mathematik verwende `"bericht-ma.rds"`. Ersetze die studienspezifischen
Angaben in `config` und alle Datenblöcke in `data`. Setze für einen echten
Durchgang `config$report$data_origin` auf `"observed"`. Die Anleitung zeigt die
Eingaben in ausführbaren R-Strukturbäumen. [Realdaten anbinden](vignettes/realdaten.qmd)

`seed` steuert die reproduzierbare Simulation; Haupttest- und Pilotierungsjahr
sind separate Angaben. Alle Beispielangaben sind synthetisch, einschließlich
Testdesign, Stichprobe, Antwortzahlen und illustrativer Cuts.
Für Mathematik steht das Profil `v3_ma_mg_ms` mit der globalen Skala `MO` und
den Schwerpunkten `MG` und `MS` bereit. Das frühere Profil `v3_ma_mg_mm`
bleibt für bestehende Eingaben mit dem Kürzel `MM` verfügbar.

`example_report()` erzeugt ein vollständiges Berichtsobjekt.
`validate_report_input()` prüft alle Eingabeblöcke. Für die PV-Eingaben und
Kennzahlen gibt es `validate_leistung_input()` und `summarise_leistung_input()`.
Die Eingabe `data$main_test` hat eine Zeile pro Modul-Item-Kombination.
Die Kennzahlen zur Haupttestauswahl stehen im Ergebnis unter `main_test`.

```r
haupttest <- kennzahlen$main_test
haupttest$modules
haupttest$tasks
plot_item_levels(demo, "DL", by = "module")
```

Die optionale Spalte `data$main_test$level_label` übernimmt die fachliche
Stufenzuordnung für jedes ausgewählte Item. Mit der optionalen Spalte
`pilot_year` wird die Herkunft nach Pilotierungsjahren berichtet.
Die zusätzliche API-Ansicht `plot_item_levels(demo, "DL")` zählt die
eindeutigen Items der Gesamtauswahl; sie wird nicht zusätzlich in den Bericht
aufgenommen. Aufgabentitel werden als `data$main_test$task_label` in R
übergeben und müssen innerhalb jeder `task_id` übereinstimmen. Der
[Haupttest-Artikel](vignettes/haupttest.qmd) zeigt die Zuordnung eigener Titel.

Kennwerte und Transformationen der ausgewählten Haupttest-Items stehen in
`main_test_stats`.

```r
demo_bericht <- example_report()
validate_report_input(demo_bericht)
ergebnisse <- summarise_report_input(demo_bericht)
ergebnisse$main_test_stats$module_statistics
ergebnisse$main_test_stats$transformations
```

Für einen umfangreicheren Beispielbericht mit mehreren hundert Pilotierungsitems,
zahlreichen Testversionen und größeren Haupttestmodulen:

```r
demo_gross <- example_report(size = "realistic", seed = 42)
```

Dieser Modus verwendet standardmäßig 2.400 Personen je Skala und 15 PVs.
`n_persons` und `n_pv` bleiben frei wählbar. Das kompakte Beispiel bleibt mit
`size = "small"` der Standard. Auch die größeren Daten sind vollständig simuliert.

Auswertungskonventionen werden separat als R-Objekt übergeben. Zum Beispiel:

```r
demo_gross$config$conventions <- report_conventions(
  discrimination_target = 0.30,
  discrimination_min = 0.15,
  infit_max = 1.15,
  infit_exception_max = 1.30
)
validate_report_input(demo_gross)
```

Dies sind Beispielwerte, keine Vorgaben für einen Durchgang. Die gelieferten
Schwellen erscheinen im Text ohne zusätzliche Klammern, etwa `0,30`, und werden im
Simulationsmodus gelb markiert. Die Konventionen steuern die Beschreibung;
die Itemauswahl und die Auswertung erfolgen weiterhin vorgelagert. Sie sind
von den Kompetenzstufengrenzen in `config$scales` getrennt. Die
[Konventionen-Anleitung](vignettes/konventionen.qmd) erläutert Wertebereiche,
Vergleichsoperatoren und die optionalen Angaben zur Verlinkung.

Wiederkehrende redaktionelle Angaben lassen sich ebenfalls direkt aus R
übergeben:

```r
demo_gross$config$editorial <- report_editorial(
  study_period = "Mai und Juni 2026",
  coding_training_sessions = 2L,
  changed_conditions_included = TRUE
)
validate_report_input(demo_gross)
```

`config$editorial` dokumentiert unter anderem Erhebungszeitraum, Schulungen,
Reliabilitätskennwerte, Softwareversionen und Auswertungsentscheidungen.
Es verändert weder die Daten noch die Auswertungspopulation. Testzeiten und
die Beschreibung der Blockfolge werden aus den Designangaben abgeleitet;
der Satz zur Blockfolge lässt sich mit `include_booklet_structure = FALSE`
ausblenden oder über `booklet_structure` redigieren. Die öffentlichen
Textbausteine verwenden die passenden Design- und Stichprobenangaben;
weitere Felder stehen für ergänzende lokale Kapitel bereit.

Für die Kodierreliabilität kann `reliability_by_scale` eine R-Tabelle mit
`scale_id`, `agreement_percent`, `cohen_kappa` und `reliability_description`
enthalten. `reliability_item_set` gibt an, für welche Items die Kennwerte
berechnet wurden. Standard sind die Pilotitems ohne Ankeritems.
Deutsch beschreibt jede Skala separat; fehlende Skalenwerte werden
nicht durch ein Gesamtergebnis ersetzt. In Mathematik hat eine gelieferte
`MO`-Zeile Vorrang vor den einzelnen globalen Reliabilitätsfeldern. Der
[Einstieg](vignettes/einstieg.qmd) zeigt ein Beispiel für Lesen und Zuhören.

Zum Berichtsobjekt gehört `data$main_test_stats` mit den Tabellen
`item_statistics` (`item_id`, `p_correct`, `logit`) und `transformations`
(`scale_id`, `target`, `intercept`, `slope`, `source_label`) sowie den
Beschreibungstexten `definitions$p_correct`, `definitions$logit` und
`definitions$population`. Je Skala werden eigene Koeffizienten für Personen
(`target = "person"`) und Items (`target = "item"`) geliefert. Die Umrechnung
lautet `Berichtswert = intercept + slope * Logitwert`. `intercept` ist der
Berichtswert bei Logit null. `slope` gibt die Berichtspunkte je +1 Logit an.
**Die Demokoeffizienten sind rein synthetisch.** Reale Itemkennwerte und
freigegebene Transformationen kommen aus der vorgelagerten Auswertung.
Bereits auf der Berichtsskala vorliegende Personen-PVs werden nicht erneut
umgerechnet. Die Word-Ausgabe bündelt Auswahl, Module, Itemkennwerte,
Aufgabenmatrix und Stufengrafiken in Abschnitt 3.1. Abschnitt 3.2 enthält die
Auswertungshinweise mit der allgemeinen Personentransformation und einer
Tabelle der Referenzmittelwerte und -standardabweichungen; Abschnitt 3.3 die
Rückmeldungsempfehlungen. Die Referenzwerte werden rechnerisch aus den
gelieferten Personenkoeffizienten dargestellt. Die R-Eingaben und Ergebnisse
enthalten weiterhin die getrennten Personen- und Itemkoeffizienten.

## Word-Bericht und Textredaktion

Für die Dokumenterzeugung wird zusätzlich [Quarto](https://quarto.org/) benötigt.
Die freigegebene Corporate-Vorlage wird mit dem Paket ausgeliefert und automatisch
verwendet (`corporate_template = NULL`). Im Quellpaket liegt sie unter
`inst/templates/eatTechReport.docx`. Demo und reale Daten verwenden dieselbe
Gestaltung mit Arial ab 11 pt und 1,5-fachem Zeilenabstand im Fließtext.
Tabellen- und Abbildungsanmerkungen sowie Fußnotentexte verwenden Arial 10 pt
und einfachen Zeilenabstand.
Bei Bedarf kann
`corporate_template` auf eine andere freigegebene DOTX- oder DOCX-Datei verweisen.

Abbildungen und Tabellen erhalten Beschriftungen mit Kapitelnummern und
Verweise im Fließtext. Verknüpfte Verweise erscheinen in Corporate-Weinrot.
Erläuterungen stehen als *Anmerkungen* außerhalb der Grafiken.
Die Kompetenzverteilung zeigt *N*, *M*, *SD* und die Stufenanteile;
zusätzliche Tabellen mit denselben PV-Kennwerten entfallen im Word-Bericht.
Die Designmatrix zeigt die Blöcke jeder Testversion ohne Minutenangaben in den
Zellen, schmale Spalten mit der Überschrift „Pause“ und ausdrücklich angegebene
Normierungsblöcke (`data$design$blocks$is_norming`). Zeiten stehen in der
Anmerkung. Die Aufgabenmatrix verwendet kurze Modulüberschriften und
Corporate-Schattierungen.

Für die automatische Aktualisierung von Inhaltsverzeichnis und Seitenzahlen
verwendet dieser Stand unter Windows zusätzlich ein installiertes Microsoft
Word. Mit der Voreinstellung `update_fields = "auto"` erfolgt dieser Schritt
ohne sichtbares Word-Fenster. Ohne verfügbare Word-Automatisierung wird das DOCX
erzeugt, aber die noch ausstehende Feldaktualisierung ausdrücklich gemeldet.

```r
# Angaben für das Deckblatt vor dem Rendern setzen:
demo_bericht$config$report$authors <- c("Erika Muster", "Max Muster")
demo_bericht$config$report$affiliation <- "Institut für Beispielstudien an der Universität Musterstadt"

bericht <- render_report(
  config = demo_bericht$config,
  data = demo_bericht$data,
  output_dir = "lokal/demo-de"
)
bericht$path
bericht$manifest$fields_updated
```

Alternativ können Autoren und gemeinsame Affiliation direkt an `example_report()` übergeben werden.
Ohne Angaben erscheinen beschreibende Platzhalter auf dem Deckblatt.

Im Modus „Simulierte Daten“ (`config$report$data_origin = "synthetic"`)
werden daten- und konfigurationsabhängige Angaben im Word-Text gelb hinterlegt,
einschließlich Tabellenwerten und Deckblattangaben. Bei realen Eingaben
(`"observed"`) entfällt diese Markierung. Noch auszufüllende Textstellen
erscheinen ebenfalls ohne eckige Klammern und sind im Simulationsmodus gelb
markiert. Sie werden vor einem realen Bericht redigiert oder über die
entsprechenden Eingabefelder befüllt.
Die fachliche Prüfung und Redaktion der Texte bleiben Teil der Vorbereitung
eines realen Berichts. Bestehende Ausgaben werden standardmäßig nicht überschrieben.

Die Texte lassen sich als Quarto-Dateien in einen eigenen Arbeitsordner kopieren:

```r
edit_report_texts("lokal/redaktion")

# Quarto-Texte in lokal/redaktion bearbeiten, dann erneut erzeugen:
bericht <- render_report(
  config = demo_bericht$config,
  data = demo_bericht$data,
  text_dir = "lokal/redaktion",
  output_dir = "lokal/demo-redigiert"
)
```

`edit_report_texts()` kopiert die 15 öffentlichen Quarto-Bausteine für den
vollständigen Bericht. Der Textordner muss alle diese Bausteine enthalten.

Reale Eingaben, Altberichte, redigierte Texte, Corporate-Berichte und ihre
Archivdateien in einem privaten, von Git ausgeschlossenen Ordner wie `lokal/`
ablegen. Der Renderer schreibt in das angegebene `output_dir`; er richtet
keinen Git-Ausschluss ein. Die freigegebene Layoutvorlage ist Bestandteil
des Pakets. Der Renderer legt einen nachvollziehbaren
Arbeitsstand ab; fachliche Vorjahresvergleiche und Randmarkierungen folgen später.

## Eingaben und fachliche Regeln

- `data$pvs` enthält die Personen-PVs auf der 500er-Berichtsskala. Die
  eindeutigen Person-Skala-Paare bestimmen die Auswertungsstichprobe je Skala.
  Erforderlich sind vollständige PV-Sätze und mindestens zwei Personen je
  Skala. Die Beispiele erzeugen standardmäßig 15 PVs je Person und Skala.
- Die Kompetenzdarstellung wertet die Personen je Skala ungewichtet und
  ohne Untergruppen aus.
- Deutsch verwendet `DL`, `DH`, `DO`, `DS`. Die Mathematik-Leitideen stehen in
  der Reihenfolge `MZ`, `MG`, `MS`, `MR`, `MD` und verweisen auf die gemeinsame
  Skala `MO`. Bestehende Eingaben dürfen `MM` anstelle von `MS` verwenden;
  beide Kürzel zugleich sind nicht zulässig.
- Kennzahlen werden zunächst je PV berechnet und danach zusammengefasst.
  Die PVs werden nicht vorab je Person gemittelt.
- Die vorgesehenen Stufen heißen Ia, Ib, II, III, IV. Reale Grenzwerte benötigen
  ein fachlich freigegebenes Skalenprofil.
- Aufgaben und Items werden über eindeutige IDs gezählt. Wiederverwendungen
  in Blöcken und Testversionen erhöhen ihre Gesamtanzahl nicht.
- `booklet_slots_from_design()` übernimmt die Reihenfolge der Testlets aus
  einem Export von `eatPrepTBA::get_design()`. Die Zuordnung zu Blöcken,
  Pausen und Instruktionen sowie deren Dauer gibt die Studie vor.
- `design_from_eatpreptba()` erzeugt `data$design` direkt aus einem Export,
  der die Item- und Testplanangaben bereits enthält. Geplante Pausen können
  separat ergänzt werden.
- `data$sample` ist eine Tabelle mit einer Zeile pro Person. Sie enthält
  `person_id`, `land` und `class_id` sowie bei Bedarf den Teilnahmestatus, die
  Hintergrundmerkmale und dokumentierte Gründe für Ausschlüsse wegen
  veränderter Testbedingungen. Das Paket zählt teilnehmende Klassen aus der
  Personenliste. Klassenzahlen aus der Rücklaufübersicht lassen sich mit
  `data$class_counts` übergeben.
- Aus `data$item_responses` berichtet das Paket bei Bedarf Minimum, Median und
  Maximum der gültigen Antworten pro Item. Die Definition erklärt Bezugsgruppe
  und Fehlwertregeln. Kennwerte der Ankeritems stehen in einer eigenen Fußnote.

Der Artikel [Testdesign und Stichprobenbeschreibung](vignettes/pilotierung.qmd)
erläutert die zusätzlichen R-Objekte `data$design` und `data$sample`.
[Kompetenzkennwerte und Plausible Values](vignettes/leistung.qmd) beschreibt
die PV-Eingaben und ihre Berechnungsregeln.
[Haupttest-Auswahl und Module](vignettes/haupttest.qmd) beschreibt das separate
Haupttestinventar, Wiederverwendungen, Pilotierungsjahre, Aufgabenmatrix und
Stufengrafiken sowie die Eingaben für den vollständigen Beispielbericht.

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
