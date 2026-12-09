# Agrarnutzungswechsel

Analysen zu Teilprojekt B des Projektberichts 5230 «Revision der Arealstatistik und Agrarnutzungswechsel» (FHNW, Geoinformation und Raumanalyse II).

- **Bericht und Website:** <https://5230-vp-gis.github.io/bericht/> (Kapitel «Kunstwiesen und Fruchtfolgen»)
- **Gerenderte Notebooks:** auf der Website unter «Arbeitsschritte»
- **Repo des Berichts:** [5230-VP-GIS/bericht](https://github.com/5230-VP-GIS/bericht)

## Fragestellung

Wie zuverlässig lässt sich die landwirtschaftliche Nutzung im Jahr 2016 anhand beobachteter Fruchtfolgemuster rekonstruieren, und welche Abweichungen zeigen sich beim Vergleich mit der Arealstatistik 2013–2018, insbesondere bei Kunstwiesen?

Grundlage sind die landwirtschaftlichen Kulturflächen des Kantons Zürich 2017–2025 und der Nordwestschweiz (BL, BS, SO) 2025, verknüpft mit den Stichprobenpunkten der Arealstatistik.

## Notebooks

Die Notebooks in `Analyse/` bauen aufeinander auf und werden in dieser Reihenfolge ausgeführt:

| Notebook | Inhalt | Ergebnisse |
|---|---|---|
| `01_Datenaufbereitung` | Arealstatistik zusammenführen, Nutzungsflächen ZH und NWS klassieren, Punkte mit Nutzungsflächen anreichern | `data/*.gpkg` |
| `02_Räumliche_Abdeckung_AS` | Erfasst die Arealstatistik die Agrarfläche der NWS im richtigen Umfang? | `Analyse/Agrarflaeche_Kantone/` |
| `03_Typisierung_ZH` | Fruchtfolgetypen und Dauer der Kunstwiesen (FF-AG-1a, FF-AG-1b) | `data/Typisierung_Fruchtfolge_ZH.gpkg` |
| `05_Uebergangsmatrizen` | Wechsel zwischen Kulturgruppen 2017–2025, Vorwärts- und Rückwärtsmatrix | `Analyse/Uebergangsmatrizen/` |
| `06_Markov_Modell` | Markov-Modell zur Rückwärtsschätzung der Kulturgruppe | `Analyse/06_Markov_Funktionen.R` |
| `07_Modellvalidierung_Zuerich` | Genauigkeit der Rückwärtsschätzung, geprüft an 2021 (FF-AG-1c) | `Analyse/Modellvalidierung_Zuerich/` |
| `08_Rekonstruktion_2016` | Kulturgruppen 2016 für die Zürcher Punkte schätzen | `Analyse/Rekonstruktion_2016/` |
| `09_Vergleich_Arealstatistik` | Rekonstruktion 2016 und Nutzung 2017 mit der Arealstatistik vergleichen (FF-AG-2) | `Analyse/Vergleich_Arealstatistik/` |

Grafiken legen die Notebooks in `Visualisierungen/` ab. Die Zuordnung der Kulturcodes zu Kulturgruppen steht in `Analyse/Kulturflaechen_Nutzungskategorien_zugeordnet.csv`.

Die Ergebnisse in `Analyse/` und `Visualisierungen/` sind im Repo gespeichert und lassen sich ohne Rohdaten ansehen. Ohne `data/` laufen nur die Notebooks 06 und 07, weil sie ausschliesslich die gespeicherten Übergangsmatrizen lesen.

## Daten

Die Rohdaten liegen nicht im Repo. Sie gehören in den Ordner `data/` (in `.gitignore`):

| Datei in `data/` | Datensatz | Quelle |
|---|---|---|
| `arealstatistik-zeitreihe_2056.gpkg` | Arealstatistik, Zeitreihe | [BFS](https://statistik.admin.ch/de/asset/32376236) |
| `arealstatistik_aktuell_2056.gpkg` | Arealstatistik, aktueller Stand | [BFS](https://dam-api.bfs.admin.ch/hub/api/dam/assets/32376237/master) |
| `Landwirtschaftliche_Kulturflachen_-Archiv-_-OGD.gpkg` | Landwirtschaftliche Kulturflächen (Archiv), Kanton Zürich | [geolion.zh.ch](https://geolion.zh.ch/geodatensatz/3172) |
| `lwb_nutzungsflaechen_v2_0_2056.gpkg`, `lwb_nutzungsflaechen_v3_0_2056.gpkg` | Nutzungsflächen (Datenmodell v2 und v3) | [geodienste.ch](https://www.geodienste.ch/services/lwb_nutzungsflaechen) |
| `swissBOUNDARIES3D_1_5_LV95_LN02.gpkg` | Kantonsgrenzen | [swisstopo](https://www.swisstopo.admin.ch/en/landscape-model-swissboundaries3d) |

Alle übrigen Dateien in `data/` erzeugt Notebook 01.

## Voraussetzungen

- R mit den Paketen `sf`, `dplyr`, `tidyr`, `ggplot2`, `here`, `survival` und `magick`
- Quarto ≥ 1.4
- Projekt über `Aggrarnutzungswechsel.Rproj` öffnen. Die Pfade werden mit `here::here()` vom Projektordner aus gebildet.

## Ordner

| Ordner | Inhalt |
|---|---|
| `Analyse/` | Notebooks und ihre Ergebnisse (CSV, RDS, GeoPackage) |
| `Visualisierungen/` | Grafiken und Karten für den Bericht |
| `data/` | Rohdaten und aufbereitete Daten (nicht im Repo) |
| `_alt/` | Frühere Skripte, nicht mehr verwendet |
| `html_githubpage/` | Gerenderte Notebooks für die Website (nicht im Repo) |

## Notebooks für die Website rendern

```bash
quarto render
```

Das rendert alle Notebooks nach `html_githubpage/` (Konfiguration in `_quarto.yml`). Von dort holt das Repo bericht sie beim nächsten Publizieren auf die Website, siehe [Website aktualisieren](https://github.com/5230-VP-GIS/bericht/blob/main/anleitungen/website.md).

**Achtung:** Beim Rendern laufen alle Notebooks vollständig und schreiben ihre Ergebnisse neu, also `data/`, die Ordner in `Analyse/`, `Visualisierungen/` und `Analyse/06_Markov_Funktionen.R`. Wenn sich an der Analyse nichts geändert hat, diese Änderungen danach verwerfen:

```bash
git status                 # prüfen, was sich geändert hat
git restore Analyse Visualisierungen
```

Geänderte `.qmd`-Dateien zuerst committen oder einzeln vom Zurücksetzen ausnehmen.
