# 07_Markov_Modell.R
# Probabilistische Rekonstruktion landwirtschaftlicher Nutzungen
# mittels einer Markov-Kette erster Ordnung

library(dplyr)
library(tidyr)
library(here)

# 1. Übergangsmatrizen einlesen ------------------------------------------------
pfad_matrizen <- here::here("Analyse", "Uebergangsmatrizen")

# Absolute Übergangsmatrix
matrix_absolut <- readRDS(file.path(pfad_matrizen, "Matrix_absolut.rds"))

# Vorwärtsmatrix
matrix_vorwaerts <- readRDS(file.path(pfad_matrizen, "Matrix_vorwaerts.rds"))

# Rückwärtsmatrix
matrix_rueckwaerts <- readRDS(file.path(pfad_matrizen, "Matrix_rueckwaerts.rds"))

# Kulturartenklassifikation einlesen
klassen <- read.csv2(here::here("Analyse","Kulturflaechen_Nutzungskategorien_zugeordnet.csv"),fileEncoding = "UTF-8-BOM")

klassen$blw_nr <- as.integer(klassen$blw_nr)

# Dimensionen kontrollieren
dim(matrix_rueckwaerts)

# 2. Rückwärtsprognose einer Beispielkultur ------------------------------------
# Bekannte Kultur im Jahr t
bekannte_kultur <- "601"

# Wahrscheinlichkeiten der Kulturen im Vorjahr
wahrscheinlichkeiten <- matrix_rueckwaerts[, bekannte_kultur]

# Wahrscheinlichkeiten absteigend sortieren
wahrscheinlichkeiten <- sort(wahrscheinlichkeiten,decreasing = TRUE)

# Die zehn wahrscheinlichsten Vorjahreskulturen anzeigen
head(wahrscheinlichkeiten, 10)

# 3. Ergebnisse der Beispielprognose aufbereiten -------------------------------
prognose_beispiel <- data.frame(
  BLW_Code = as.integer(names(wahrscheinlichkeiten)),
  Wahrscheinlichkeit = as.numeric(wahrscheinlichkeiten)) |>
  left_join(
    klassen |> select(blw_nr, blw_name),
    by = c("BLW_Code" = "blw_nr")) |>
  mutate(
    Prozent = round(Wahrscheinlichkeit * 100, 2)) |>
  select(
    BLW_Code,
    blw_name,
    Wahrscheinlichkeit,
    Prozent)

# Die zehn wahrscheinlichsten Kulturen anzeigen
print(head(prognose_beispiel, 10))

# Kontrolle: Summe der Wahrscheinlichkeiten
sum(prognose_beispiel$Wahrscheinlichkeit)

# 4. Markov-Funktion erstellen -------------------------------------------------
markov_rueckwaerts <- function(blw_code, matrix) {
  
  # BLW-Code in Zeichenkette umwandeln
  blw_code <- as.character(blw_code)
  
  # Prüfen, ob der Kulturcode in der Matrix vorhanden ist
  if (is.na(blw_code) ||
      !blw_code %in% colnames(matrix)) {
    return(NULL)}
  
  # Wahrscheinlichkeiten aus der entsprechenden Spalte der Rückwärtsmatrix auslesen
  wahrscheinlichkeiten <- matrix[, blw_code]
  
  # Prüfen, ob Wahrscheinlichkeiten berechnet werden können
  if (anyNA(wahrscheinlichkeiten)) {
    return(NULL)}
  
  # Wahrscheinlichkeitsverteilung als Tabelle ausgeben
  ergebnis <- data.frame(
    BLW_Code = as.integer(names(wahrscheinlichkeiten)),
    Wahrscheinlichkeit = as.numeric(wahrscheinlichkeiten)) |>
    arrange(desc(Wahrscheinlichkeit))
  
  return(ergebnis)}

# 5. Markov-Funktion testen ----------------------------------------------------
# Kunstwiese
head(markov_rueckwaerts(601, matrix_rueckwaerts), 10)

# Winterweizen
head(markov_rueckwaerts(513, matrix_rueckwaerts), 10)

# Silo- und Grünmais
head(markov_rueckwaerts(521, matrix_rueckwaerts), 10)

# Dauerwiese
head(markov_rueckwaerts(613, matrix_rueckwaerts), 10)

# Kultur ohne berechenbare Rückwärtswahrscheinlichkeit
markov_rueckwaerts(590, matrix_rueckwaerts)

# 6. Wahrscheinlichste Vorjahreskultur bestimmen -------------------------------
markov_prognose <- function(blw_code, matrix, top_n = 3) {
  # Wahrscheinlichkeitsverteilung berechnen
  ergebnis <- markov_rueckwaerts(blw_code, matrix)
  
  # Falls keine Prognose möglich ist
  if (is.null(ergebnis)) {
    return(data.frame(
      Rang = NA_integer_,
      Prognose_BLW = NA_integer_,
      Wahrscheinlichkeit = NA_real_,
      Prozent = NA_real_))}
  
  # Wahrscheinlichste Kulturen auswählen
  ergebnis |>
    filter(Wahrscheinlichkeit > 0) |>
    slice_head(n = top_n) |>
    rename(Prognose_BLW = BLW_Code) |>
    mutate(
      Rang = row_number(),
      Prozent = round(Wahrscheinlichkeit * 100, 2)
    ) |>
    select(
      Rang,
      Prognose_BLW,
      Wahrscheinlichkeit,
      Prozent)}
# 6.1 Funktion testen
markov_prognose(601, matrix_rueckwaerts)
markov_prognose(513, matrix_rueckwaerts)
markov_prognose(521, matrix_rueckwaerts)
markov_prognose(613, matrix_rueckwaerts)

# 7. Prognoseunsicherheit bestimmen --------------------------------------------
markov_unsicherheit <- function(blw_code, matrix) {
  
  # Vollständige Wahrscheinlichkeitsverteilung berechnen
  ergebnis <- markov_rueckwaerts(blw_code, matrix)
  
  # Falls keine Prognose möglich ist
  if (is.null(ergebnis)) {
    return(data.frame(
      Top1 = NA_real_,
      Top3 = NA_real_,
      Abstand = NA_real_,
      Entropie = NA_real_))}
  
  # Wahrscheinlichkeiten extrahieren
  p <- ergebnis$Wahrscheinlichkeit
  
  # Höchste Wahrscheinlichkeit
  top1 <- p[1]
  
  # Summe der drei höchsten Wahrscheinlichkeiten
  top3 <- sum(head(p, 3))
  
  # Abstand zwischen erster und zweiter Prognose
  abstand <- if (length(p) >= 2) p[1] - p[2] else p[1]
  
  # Entropie berechnen (Nullwerte ausschliessen)
  p_positiv <- p[p > 0]
  
  entropie <- -sum(p_positiv * log(p_positiv))
  
  # Entropie auf Werte zwischen 0 und 1 normalisieren
  entropie_norm <- if (length(p) > 1) {
    entropie / log(length(p))
  } else {
    0}
  
  # Ergebnisse ausgeben
  data.frame(
    Top1 = top1,
    Top3 = top3,
    Abstand = abstand,
    Entropie = entropie_norm)}

# Kunstwiese
markov_unsicherheit(601, matrix_rueckwaerts)

# Winterweizen
markov_unsicherheit(513, matrix_rueckwaerts)

# Silo- und Grünmais
markov_unsicherheit(521, matrix_rueckwaerts)

# Dauerwiese
markov_unsicherheit(613, matrix_rueckwaerts)

# Nicht berechenbare Kultur
markov_unsicherheit(590, matrix_rueckwaerts)

# 8. Modellfunktionen speichern ------------------------------------------------
pfad_modell <- here::here(
  "Analyse", "08_Markov_Funktionen.R")

# Erstellte Funktionen exportieren
dump(c(
    "markov_rueckwaerts",
    "markov_prognose",
    "markov_unsicherheit"),
  file = pfad_modell)
