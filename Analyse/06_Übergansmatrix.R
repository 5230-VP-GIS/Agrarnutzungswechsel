# Die Vorwärtsmatrix beschreibt die Wahrscheinlichkeit, mit der auf eine
# bestimmte Kultur im Folgejahr eine andere oder dieselbe Kultur folgt (t → t+1).
#
# Die Rückwärtsmatrix beschreibt die Wahrscheinlichkeit, mit der eine bestimmte
# Kultur im vorhergehenden Jahr angebaut wurde (t → t-1).
#
# Beide Matrizen basieren auf sämtlichen gültigen Jahresübergängen von
# 2017 bis 2025. Für die Rekonstruktion der landwirtschaftlichen Nutzung
# im Jahr 2016 wird die Rückwärtsmatrix verwendet.
#
# Dabei wird angenommen, dass die beobachteten Übergangswahrscheinlichkeiten
# auch für den Zeitraum 2016–2017 repräsentativ sind.
# ------------------------------------------------------------------------------

library(sf)
library(dplyr)
library(tidyr)
library(ggplot2)
library(here)

# 1. Daten Einlesen ------------------------------------------------------------
# Pfad zu den aufbereiteten Daten
pfad_daten <- here::here("data","Arealstatistik_Kulturflaechen.gpkg")

# Daten einlesen
punkte <- st_read(pfad_daten, quiet = TRUE)

# Geometrie entfernen, da keine räumliche Analyse nötig ist
daten <- st_drop_geometry(punkte)

# Nur Punkte berücksichtigen, die mindestens einmal auf einer Kulturfläche lagen
daten <- daten |>
  filter(mind_einmal_kulturflaeche == TRUE)
daten
# Anzahl verbleibender Punkte
nrow(daten)

# 2. Daten ins Long-Format bringen ---------------------------------------------
# Untersuchungsjahre festlegen
jahre <- 2017:2025

# Umstrukturierung ins Long-Format
daten_long <- daten |>
  select(RELI,all_of(paste0("X", jahre, "_blw_nr"))) |>
  pivot_longer(
    cols = -RELI,
    names_to = "Jahr",
    values_to = "BLW_Code") |>
  mutate(
    Jahr = as.integer(gsub("X|_blw_nr", "", Jahr)),
    BLW_Code = as.integer(BLW_Code)) |>
  arrange(RELI, Jahr)

# Ergebnis kontrollieren
head(daten_long, 20)

# 3. Übergänge zwischen den Jahren berechnen -----------------------------------
# Jahresübergänge pro AS-Punkt erstellen
uebergaenge <- daten_long |>
  group_by(RELI) |>
  arrange(Jahr, .by_group = TRUE) |>
  mutate(
    Jahr_nachher = lead(Jahr),
    Kultur_vorher = BLW_Code,
    Kultur_nachher = lead(BLW_Code)) |>
  ungroup() |>
  filter(
    Jahr_nachher == Jahr + 1,
    !is.na(Kultur_vorher),
    !is.na(Kultur_nachher)) |>
  select(
    RELI,
    Jahr,
    Jahr_nachher,
    Kultur_vorher,
    Kultur_nachher)

# Ergebnis kontrollieren
head(uebergaenge, 20)

# Anzahl gültiger Übergänge
nrow(uebergaenge)

# 4. Daten kontrollieren -------------------------------------------------------
# Anzahl Übergänge pro Jahresperiode
uebergaenge |>
  count(Jahr, Jahr_nachher)

# Anzahl unterschiedlicher Kulturarten
length(unique(c(
  uebergaenge$Kultur_vorher,
  uebergaenge$Kultur_nachher)))

# Häufigste Kulturübergänge
uebergaenge |>
  count(Kultur_vorher, Kultur_nachher, sort = TRUE) |>
  head(20)
# 5. Kulturarten untersuchen und filtern -------------------
# 5.1 Häufigkeit der einzelnen Kulturarten
# Kulturen, die nur als Ausgangskultur vorkommen
setdiff(
  rownames(matrix_absolut),
  colnames(matrix_absolut))

# Kulturen, die nur als Folgekultur vorkommen
setdiff(
  colnames(matrix_absolut),
  rownames(matrix_absolut))

# Häufigkeit der einzelnen Kulturarten
kultur_haeufigkeit <- daten_long |>
  filter(!is.na(BLW_Code)) |>
  count(BLW_Code, sort = TRUE) |>
  mutate(
    Anteil = round(n / sum(n) * 100, 3))

# Die 30 häufigsten Kulturarten anzeigen
print(head(kultur_haeufigkeit, 30))

# Die 30 seltensten Kulturarten anzeigen
print(tail(kultur_haeufigkeit, 30))

# 5.2 Kulturartenklassifikation einlesen und verknüpfen
# Bestehende Kulturartenklassifikation einlesen
klassen <- read.csv2(
  here::here("Analyse","Kulturflaechen_Nutzungskategorien_zugeordnet.csv"), fileEncoding = "UTF-8-BOM")

klassen$blw_nr <- as.integer(klassen$blw_nr)

# Kulturarten mit Häufigkeiten verknüpfen
kultur_uebersicht <- kultur_haeufigkeit |>
  left_join(
    klassen,
    by = c("BLW_Code" = "blw_nr"))

# Übersicht anzeigen
View(kultur_uebersicht)

# Vorhandene Klassifikationen untersuchen
unique(klassen$Fruchtfolge)
unique(klassen$Dauer)
unique(klassen$Erscheinung)

# 5.3 Relevante Kulturarten auswählen
# Relevante Erscheinungskategorien definieren
relevante_kategorien <- c(
  "Acker",
  "Acker (Brache/Streifen)",
  "Grasland (Kunstwiese)",
  "Grasland",
  "Grasland (Streue)")

# Zugehörige BLW-Codes bestimmen
relevante_codes <- klassen |>
  filter(Erscheinung %in% relevante_kategorien) |>
  pull(blw_nr)

# Anzahl relevanter Kulturcodes
length(relevante_codes)

# Jahresübergänge filtern
uebergaenge_gefiltert <- uebergaenge |>
  filter(
    Kultur_vorher %in% relevante_codes,
    Kultur_nachher %in% relevante_codes)

# 5.4 Filterung kontrollieren
# Anzahl Übergänge vor der Filterung
nrow(uebergaenge)

# Anzahl Übergänge nach der Filterung
nrow(uebergaenge_gefiltert)

# Anteil verbleibender Übergänge in Prozent
nrow(uebergaenge_gefiltert) /
  nrow(uebergaenge) * 100

# Anzahl verbleibender unterschiedlicher Kulturarten
length(unique(c(
  uebergaenge_gefiltert$Kultur_vorher,
  uebergaenge_gefiltert$Kultur_nachher)))

# Ausgeschlossene Kulturarten anzeigen
kultur_uebersicht |>
  filter(!BLW_Code %in% relevante_codes) |>
  select(BLW_Code, blw_name, Erscheinung, n, Anteil) |>
  print(n = Inf)

# 6. Absolute Übergangsmatrix ----------------------------
# Alle relevanten, tatsächlich vorkommenden BLW-Codes
kulturcodes <- sort(unique(c(
  uebergaenge_gefiltert$Kultur_vorher,
  uebergaenge_gefiltert$Kultur_nachher)))

# Quadratische Übergangsmatrix erstellen
matrix_absolut <- table(
  factor(
    uebergaenge_gefiltert$Kultur_vorher,
    levels = kulturcodes),
  factor(
    uebergaenge_gefiltert$Kultur_nachher,
    levels = kulturcodes))

# Achsen beschriften
names(dimnames(matrix_absolut)) <- c(
  "Ausgangskultur",
  "Folgekultur")

# Kontrolle
dim(matrix_absolut)
sum(matrix_absolut)

# Matrix anzeigen
View(matrix_absolut)

# 7. Vorwärtsmatrix berechnen --------------------------------------------------
# Vorwärts gerichtete Übergangswahrscheinlichkeiten
matrix_vorwaerts <- prop.table(
  matrix_absolut,
  margin = 1)

# Wahrscheinlichkeiten in Prozent anzeigen
round(matrix_vorwaerts * 100, 2)

# Kontrolle: Jede Zeile muss die Summe 1 ergeben
rowSums(matrix_vorwaerts)

# 8. Rückwärtsmatrix berechnen -------------------------------------------------
# Rückwärts gerichtete Übergangswahrscheinlichkeiten
matrix_rueckwaerts <- prop.table(
  matrix_absolut,
  margin = 2)

# Wahrscheinlichkeiten in Prozent anzeigen
round(matrix_rueckwaerts * 100, 2)

# Kontrolle: Jede Spalte muss die Summe 1 ergeben
colSums(matrix_rueckwaerts)

# 9. Kontrolle der Matrizen ----------------------------------------------------
# Dimensionen überprüfen
dim(matrix_absolut)

# Anzahl Jahresübergänge überprüfen
sum(matrix_absolut)

# Kulturen ohne beobachtete Vorwärtsübergänge
rownames(matrix_absolut)[
  rowSums(matrix_absolut) == 0]

# Kulturen ohne beobachtete Rückwärtsübergänge
colnames(matrix_absolut)[
  colSums(matrix_absolut) == 0]

# Kontrolle der Wahrscheinlichkeitssummen
rowSums(matrix_vorwaerts)
colSums(matrix_rueckwaerts)

# Kontrolle auf fehlende Wahrscheinlichkeiten
anyNA(matrix_vorwaerts)
anyNA(matrix_rueckwaerts)

# 9.1 NaN ersetzen und untersuchen welche Arten das sind -----------------------
# NaN durch NA ersetzen
matrix_vorwaerts[is.nan(matrix_vorwaerts)] <- NA_real_
matrix_rueckwaerts[is.nan(matrix_rueckwaerts)] <- NA_real_

# Kulturarten mit fehlenden Übergangswahrscheinlichkeiten
problem_codes <- c(567, 576, 693, 590, 694)

kultur_uebersicht |>
  filter(BLW_Code %in% problem_codes) |>
  select(
    BLW_Code,
    blw_name,
    Erscheinung,
    n,
    Anteil) |>
  print(n = Inf)

# Vorwärtsmatrix: Alle berechenbaren Zeilen ergeben 1
all(
  abs(rowSums(matrix_vorwaerts) - 1) < 1e-10,
  na.rm = TRUE)

# Rückwärtsmatrix: Alle berechenbaren Spalten ergeben 1
all(
  abs(colSums(matrix_rueckwaerts) - 1) < 1e-10,
  na.rm = TRUE)

# 10. Visualisierung der Übergangsmatrizen -------------------------------------
# 10.1 Häufigste relevante Kulturarten bestimmen
top_15 <- kultur_haeufigkeit |>
  filter(BLW_Code %in% kulturcodes) |>
  arrange(desc(n)) |>
  slice_head(n = 15) |>
  pull(BLW_Code) |>
  as.character()

print(top_15)

# 10.2 Matrizen ins Long-Format umwandeln
vorwaerts_long <- as.data.frame(
  as.table(matrix_vorwaerts))

rueckwaerts_long <- as.data.frame(
  as.table(matrix_rueckwaerts))

# Spalten einheitlich benennen
names(vorwaerts_long) <- c(
  "Ausgangskultur", "Folgekultur", "Wahrscheinlichkeit")

names(rueckwaerts_long) <- c(
  "Ausgangskultur", "Folgekultur", "Wahrscheinlichkeit")

# 10.3 Funktion zur Visualisierung der Matrizen
heatmap_erstellen <- function(matrix_long, titel) {
  matrix_long |>
    filter(
      Ausgangskultur %in% top_15,
      Folgekultur %in% top_15) |>
    mutate(
      Ausgangskultur = factor(
        Ausgangskultur, levels = rev(top_15)),
      Folgekultur = factor(
        Folgekultur, levels = top_15),
      Wahrscheinlichkeit_prozent = Wahrscheinlichkeit * 100,
      Klasse = case_when(
        is.na(Wahrscheinlichkeit_prozent) ~ NA_character_,
        Wahrscheinlichkeit_prozent <= 10 ~ "0–10%",
        Wahrscheinlichkeit_prozent <= 20 ~ "10.1–20%",
        Wahrscheinlichkeit_prozent <= 30 ~ "20.1–30%",
        Wahrscheinlichkeit_prozent <= 40 ~ "30.1–40%",
        Wahrscheinlichkeit_prozent <= 50 ~ "40.1–50%",
        Wahrscheinlichkeit_prozent <= 60 ~ "50.1–60%",
        Wahrscheinlichkeit_prozent <= 70 ~ "60.1–70%",
        Wahrscheinlichkeit_prozent <= 80 ~ "70.1–80%",
        Wahrscheinlichkeit_prozent <= 90 ~ "80.1–90%",
        TRUE ~ "90.1–100%"),
      Klasse = factor(
        Klasse,
        levels = c(
          "0–10%", "10.1–20%", "20.1–30%", "30.1–40%",
          "40.1–50%", "50.1–60%", "60.1–70%", "70.1–80%",
          "80.1–90%", "90.1–100%"))) |>
    ggplot(aes(
      x = Folgekultur,
      y = Ausgangskultur,
      fill = Klasse)) +
    geom_tile(color = "white", show.legend = TRUE) +
    geom_text(
      aes(
        label = ifelse(
          !is.na(Wahrscheinlichkeit),
          sprintf("%.1f", Wahrscheinlichkeit * 100),
          "")),size = 2.5) +
    scale_fill_manual(
      values = c(
        "0–10%"   = "#e5f5e0",
        "10.1–20%"  = "#c7e9c0",
        "20.1–30%"  = "#a1d99b",
        "30.1–40%"  = "#74c476",
        "40.1–50%"  = "#41ab5d",
        "50.1–60%"  = "#238b45",
        "60.1–70%"  = "#006d2c",
        "70.1–80%"  = "#005a24",
        "80.1–90%"  = "#00441b",
        "90.1–100%" = "#002d13"),
      drop = FALSE,
      na.value = "grey80",
      name = "Wahrscheinlichkeit") +
    scale_x_discrete(position = "top") +
    coord_equal() +
    labs(
      title = titel,
      subtitle = "Die 15 häufigsten relevanten Kulturarten",
      x = "Kultur im Folgejahr",
      y = "Kultur im Ausgangsjahr") +
    theme_minimal() +
    theme(
      panel.grid = element_blank(),
      axis.text.x.top = element_text(
        angle = 90,
        hjust = 1,
        vjust = 0.5))}

# 10.4 Vorwärtsmatrix visualisieren
plot_vorwaerts <- heatmap_erstellen(
  vorwaerts_long,
  "Vorwärtsgerichtete Übergangswahrscheinlichkeiten")
print(plot_vorwaerts)

# 10.5 Rückwärtsmatrix visualisieren
plot_rueckwaerts <- heatmap_erstellen(
  rueckwaerts_long,
  "Rückwärtsgerichtete Übergangswahrscheinlichkeiten")
print(plot_rueckwaerts)

# 11. Ergebnisse speichern --------------------------------
# Ausgabeordner definieren
pfad_ausgabe_vis <- here::here("Visualisierungen", "Uebergangsmatrizen")
pfad_ausgabe_csv <- here::here("Analyse", "Uebergangsmatrizen")

# Ordner erstellen, falls noch nicht vorhanden
dir.create(pfad_ausgabe_vis,recursive = TRUE,showWarnings = FALSE)
dir.create(pfad_ausgabe_csv,recursive = TRUE,showWarnings = FALSE)

# Matrizen als csv und rds speichern 
# (RDS: bei einem RDS Format bleiben die Datenstrukturen, Attributnamen und Datentypen erhalten)
# Absolute Übergangsmatrix speichern
write.csv2(
  matrix_absolut,
  file.path(pfad_ausgabe_csv, "Matrix_absolut.csv"))
saveRDS(
  matrix_absolut,
  file.path(pfad_ausgabe_csv, "Matrix_absolut.rds"))

# Vorwärtsmatrix speichern
write.csv2(
  matrix_vorwaerts,
  file.path(pfad_ausgabe_csv, "Matrix_vorwaerts.csv"))
saveRDS(
  matrix_vorwaerts,
  file.path(pfad_ausgabe_csv, "Matrix_vorwaerts.rds"))

# Vorwärtsmatrix als PNG speichern
ggsave(
  filename = file.path(
    pfad_ausgabe_vis, "Heatmap_vorwaerts.png"),
  plot = plot_vorwaerts,
  width = 25,
  height = 20,
  units = "cm",
  dpi = 300,
  bg = "white")

# Rückwärtsmatrix speichern
write.csv2(
  matrix_rueckwaerts,
  file.path(pfad_ausgabe_csv, "Matrix_rueckwaerts.csv"))
saveRDS(
  matrix_rueckwaerts,
  file.path(pfad_ausgabe_csv, "Matrix_rueckwaerts.rds"))

# Rückwärtsmatrix als PNG speichern
ggsave(
  filename = file.path(
    pfad_ausgabe_vis, "Heatmap_rueckwaerts.png"),
  plot = plot_rueckwaerts,
  width = 25,
  height = 20,
  units = "cm",
  dpi = 300,
  bg = "white")

# Einzelne Jahresübergänge speichern
# Werden später für die Modellvalidierung benötigt
saveRDS(
  uebergaenge_gefiltert,
  file.path(pfad_ausgabe_csv, "Kulturuebergaenge.rds"))
