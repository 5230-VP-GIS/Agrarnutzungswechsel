# - Für jeden Punkt die jährliche Abfolge der Nutzungskategorien erstellen.
# - Zwei Betrachtungsweisen unterscheiden:
#  – Kulturartenbasierte Betrachtung: Ackerkulturen, temporäre Kunstwiesen und Dauergrünland werden differenziert betrachtet, um Wechsel der landwirtschaftlichen Nutzung sichtbar zu machen.
#  – Inventarkonforme Betrachtung: Die Kulturarten werden gemäss der Schweizer Inventarmethodik den IPCC-Landnutzungskategorien Cropland (Ackerland) und Grassland (Grünland) zugeordnet. Temporäre Kunstwiesen innerhalb regulärer Ackerfruchtfolgen werden dabei als Cropland behandelt.
# - Die Häufigkeit der Wechsel pro Punkt sowie den Anteil der Punkte mit mindestens einem Wechsel bestimmen.
# - Unterschiede zwischen den beiden Betrachtungsweisen auswerten.

library(sf)
library(ggplot2)
library(dplyr)
library(tidyr)
library(readxl)

pfad_areal_kultur <- here::here("data", "Arealstatistik_Kulturflaechen.gpkg")
pfad_areal_kultur <- here::here("data", "Arealstatistik_Kulturflaechen.gpkg")
pfad_BLW_klassen <- here::here("Analyse", "Klassifikation_Nutzungskategorien.csv")
pfad_as_klassen <- here::here("Analyse", "Variablen_Arealstatistik.xlsx")

# Daten einlesen

as_kf <- st_read(pfad_areal_kultur)
as_kf

# Klassifikation der Nutzungskategorien einlesen
klassifikation <- read.csv(
  pfad_BLW_klassen,
  sep = ";",
  colClasses = "character",
  fileEncoding = "UTF-8-BOM")

# Klassifikation aus Excel-Datei einlesen
klassen_as72 <- read_excel(
  pfad_as_klassen,
  sheet = "Codes AS_72")

# Klassifikation AS18_27 aus Excel-Datei einlesen
klassen_as27 <- read_excel(
  pfad_as_klassen,
  sheet = "Codes AS_27")

# Daten vorbereiten
jahre <- 2017:2025 # Jahre die auf der X-Achse dargestellt werden in eine Liste schreiben

# |> Pipe-Operator. Er gibt das Ergebnis eines Verarbeitungsschritts an die nächste Funktion weiter
punkte <- as_kf |> 
  st_drop_geometry() |> # entfernt die Geometrie, weil ich die räumliche Lage nicht benötige
  slice_head(n = 10) |> # wählt die ersten 10 Zeilen aus -> damit alle Punkte darsgestellt werden muss diese Zeile ausgeschaltet werden
  mutate(
    punkt = row_number(), #erstellt ein neues Attribut punkt und versieht diese mit neuen Zahlen von 1 bis ...
    RELI = as.character(RELI)) # wandelt die Punktnummer in ein Textfeld um

# Kulturflächen (BLW) aufbereiten
blw <- punkte |>
  select(punkt,RELI,matches("^X20[0-9]{2}_blw_(nr|name)$") ) |> # wählt die relevanten Spalten aus: hier punkt, RELI, und alle Attribute die dem Muster "^X20[0-9]{2}_blw_(nr|name)$" entsprechen (z.B. X2019_blw_nr und X2019_blw_name)
  pivot_longer(
    cols = -c(punkt, RELI), # hier wird festgelegt welche Spalten umgewandelt werde, mit dem - wird gesagt welche Attribute (Spalten) ausgeschlossen werden sollen
    names_to = c("jahr", ".value"), # hier wird definiert wie die Informationen aus den bisherigen Spaltennamen gespeichert werden sollen
    names_pattern = "X([0-9]{4})_blw_(nr|name)") |> # hier wird festgelegt wie die Spaltennamen zerlegt werden sollen -> die () markieren die Bestandteile 
  # Daten liegen vorher im Wide-Format vor -> werden in Long-Format umgewandelt also gibt es ein neue Attribute Jahr, nr, name (Informationen werden jeweils aus den Attributen X20.._blw_nr/name genommen) -> Ergebnis: eine Zeile Pro Punkt und  Jahr
  mutate(
    jahr = as.integer(jahr), # hier wird festgelegt, dass das Attribut jahr ein integer ist
    klasse = as.character(nr), # hier wird festgelegt, dass klasse als Text gespeichert wird, das ursprüngliche Attribut (wie die Information vorher gespeichert wurde) heisst nr.
    klassenname = as.character(name), # hier wird festgelegt, dass klassenname als Text gespeichert wird, das ursprüngliche Attribut heisst name
    typ = "BLW", # # hier wird ein neues Attribut (typ) festgelegt. Alle zeilen bekommen den Wert BLW
    y = (punkt - 1) * 4 + 3) |> # hier wird festegelegt auf welcher Höhe der BLW-Balken im Diagramm dargestellt wird
  select(punkt, RELI, jahr, klasse, klassenname, typ, y) # hier wird festegelegt welche Attribute im Datensatz blw gespeichert werden

# Arealstatistik aufbereiten
as72 <- punkte |>
  select(punkt, RELI, AS18_72) |> # selegtiert die benötigten Spalten 
  crossing(jahr = jahre) |> # erstellt für jedes Jahr (2017 - 2025) den Wert der bei der AS18_72 benötigt wird
  transmute(
    punkt, # bleibt unverändert
    RELI, # bleibt unverändert
    jahr, # bleibt unverändert
    klasse = as.character(AS18_72), # Datentyp wird auf Text geändert und das attribut AS18_72 heisst neu klasse
    typ = "AS18_72", # neues Attribut typ, alle Zeilen enthalten den Wert "AS18_72"
    y = (punkt - 1) * 4 + 1) # Position des as27-Balken im Diagramm
# mutate() behält grundsätzlich alle bestehenden Spalten und ergänzt oder verändert sie.
# transmute() behält nur die angegebenen und neu erstellten Spalten.

as27 <- punkte |>
  select(punkt, RELI, AS18_27) |>
  crossing(jahr = jahre) |>
  transmute(
    punkt,
    RELI,
    jahr,
    klasse = as.character(AS18_27),
    typ = "AS18_27",
    y = (punkt - 1) * 4 + 2)
# siehe Beschreibung oben (as72)

# Datensätze zusammenführen
plot_daten <- bind_rows(as72, as27, blw) |> # fügt alle Datensätze zusammen
  mutate( # zusätzliche Spalten erstellen
    beschriftung = if_else(is.na(klasse), "", klasse), # neue klasse Beschriftung: if_else(Bedingung, Wert_wenn_TRUE, Wert_wenn_FALSE) -> Wenn es beim Attribut klasse keinen wert gibt dann ist er leer ansonsten gilt der Wert beim Attribut klasse
    farbklasse = case_when(
      typ == "BLW" & is.na(klasse) ~ "Keine Daten", # wenn Typ == BLW und es keinen wert beim attribut klasse gibt wird der Text "keine Daten" hinzugefügt 
      is.na(klasse) ~ "Keine Daten", # schaut falls beim Attribut klasse (unabhängig ab AS oder BLW) kein wert vorhanden ist -> wenn ja dann wird der Text "keine Daten" hinzugefügt
      TRUE ~ paste(typ, klasse, sep = "_"))) # falls keine der obigen bedinnungen zutrift wird der im Attribut farbklasse ein neuer Wert zusammengesetzt aus typ und klasse und sepatiert mit einem Underscore
plot_daten

# Namen der 72er-Klassifikation
namen_as72 <- klassen_as72 |>
  filter(!is.na(CODE), !is.na(LABEL_DE)) |> # Es werden nur Zeilen behalten, bei denen sowohl die Klassennummer als auch der Klassenname vorhanden sind.
  mutate(CODE = as.character(CODE)) |> # klassennummern in text umwandeln
  distinct(CODE, .keep_all = TRUE) |> # entfernt toppelte klassennummern
  select(CODE, LABEL_DE) |> # wählt die splaten Code und die deutsche Beschreibung aus
  tibble::deframe() # hier wird aus dem Dataframe ein benannter Vektor erstellt -> Code liefert den namen des Vektors, label_de liefert den dazugehörigen wert

# Namen der 27er-Klassifikation
namen_as27 <- klassen_as27 |>
  filter(!is.na(CODE), !is.na(LABEL_DE)) |>
  mutate(CODE = as.character(CODE)) |>
  distinct(CODE, .keep_all = TRUE) |>
  select(CODE, LABEL_DE) |>
  tibble::deframe()
# siehe Beschreibung oben (name_as72)

# BLW-Klassennamen aus der CSV übernehmen
namen_blw <- setNames(
  klassifikation$blw_name,
  klassifikation$blw_nr)

# Alle vorhandenen Klassen ermitteln
klassen <- unique(plot_daten$farbklasse) # unique() entfernt doppelte Werte

# "Keine Daten" herausnehmen
klassen_ohne_na <- setdiff(klassen, "Keine Daten") # setdiff() bildet die Differenz zwischen zwei Mengen, sie gibt alle Werte aus dem ersten Argument (klassen) zurück die nicht im zweiten Argument ("keine Daten") vorkommen
# klassen: Alle vorkommenden Klassen einschliesslich "Keine Daten"
# "Keine Daten": Der Wert, der entfernt werden soll

# Farben für die Nutzungskategorien definieren
# Benannten Vektor erstellen, der jeder übergeordneten Nutzungskategorie einen bestimmten Farbcode zuordnet.
farben_gruppen <- c(
  "Ackerland" = "#D9B38C",       # Helles Braun
  "Kunstwiese" = "#B8D9A3",      # Helles Grün
  "Dauergruenland" = "#4F8754",  # Dunkles Grün
  "Sonstige" = "#A8B7C5",        # Graublau
  "Keine Daten" = "#CCCCCC" )     # Grau

# Funktion zur Zuordnung der Farben erstellen
# Es wird eine eigene Funktion definiert, die für jede Klassifikation die passende Farbe bestimmt. x entspricht jeweils einer Klasse aus dem Vektor klassen_ohne_na (z.B. "BLW_0513" oder "AS18_72_41").
farbe_zuordnen <- function(x) {
  # Prüft, ob der Klassenwert "Keine Daten" entspricht. Falls ja, wird die graue Farbe zurückgegeben. return() beendet die Funktion für diesen Wert.
  if (x == "Keine Daten") {
    return(farben_gruppen["Keine Daten"])}
  
  # BLW-Klassen zuordnen
  # startsWith() prüft, ob der Klassenwert mit "BLW_" beginnt. Falls dies zutrifft, wird der folgende Code ausgeführt.
  if (startsWith(x, "BLW_")) {
    # sub() entfernt den Präfix "BLW_". Beispiel: "BLW_0513" wird zu "0513".
    nr <- sub("^BLW_", "", x)
    # Mit namen_blw[nr] wird anhand der Klassennummer der passende Klassenname aus der CSV-Zuordnung gesucht. unname() entfernt den Namen des Vektorelements.
    name <- unname(namen_blw[nr])
    # Falls kein Klassenname gefunden wurde (NA), erhält die Klasse die Farbe für "Sonstige".
    if (is.na(name)) {
      return(farben_gruppen["Sonstige"])}
    # grepl() überprüft, ob der Klassenname eine bestimmte Zeichenfolge enthält. ignore.case = TRUE ignoriert Gross-/Kleinschreibung. Wird "kunstwies" gefunden, wird die Klasse der Kategorie Kunstwiese zugeordnet.
    if (grepl("kunstwies", name, ignore.case = TRUE)) {
      return(farben_gruppen["Kunstwiese"])}
    # Prüft, ob der Klassenname eine der folgenden Zeichenfolgen enthält: dauerwies, weide, wiesen oder grünland.
    # Das Zeichen | bedeutet ODER. Trifft eine der Bedingungen zu, wird der Klasse die Farbe für Dauergrünland zugewiesen.
    if (grepl("dauerwies|weide|wiesen|grünland", name, ignore.case = TRUE )) {
      return(farben_gruppen["Dauergruenland"])}
    # Falls keine der vorherigen Bedingungen zutrifft, wird die BLW-Klasse als Ackerland behandelt. Dazu gehören beispielsweise Winterweizen, Zuckerrüben oder Raps.
    return(farben_gruppen["Ackerland"])}

  # Arealstatistik-Klassen zuordnen
  # Prüft, ob die Klasse zur Arealstatistik mit 72 Nutzungskategorien gehört.
  if (startsWith(x, "AS18_72_")) {
    # Entfernt den Präfix und behält die Klassennummer.
    nr <- sub("^AS18_72_", "", x)
    # Sucht den passenden Klassennamen im Vektor namen_as72.
    name <- unname(namen_as72[nr])
    # Falls die Klasse nicht zu AS18_72 gehört, wird geprüft, ob sie zu AS18_27 gehört.
  } else if (startsWith(x, "AS18_27_")) {
    # Entfernt den Präfix AS18_27_.
    nr <- sub("^AS18_27_", "", x)
    # Sucht den passenden Klassennamen im Vektor namen_as27.
    name <- unname(namen_as27[nr])
  } else {
    # Falls die Klasse weder zur AS18_72 noch zur AS18_27 gehört, wird sie als "Sonstige" eingefärbt.
    return(farben_gruppen["Sonstige"])}
  
  # Arealstatistik-Klassen nach Nutzung einteilen
  # Prüft, ob für die Arealstatistik-Klasse ein Klassenname gefunden wurde. Falls nicht, wird die Farbe für "Sonstige" verwendet.
  if (is.na(name)) {
    return(farben_gruppen["Sonstige"])}
  # Prüft, ob der Klassenname die Zeichenfolgen "acker", "obst", "reb" oder "gartenbau" enthält. Falls ja, wird die Klasse als Ackerland eingefärbt.
  if (grepl("acker|obst|reb|gartenbau", name, ignore.case = TRUE)) {
    return(farben_gruppen["Ackerland"])}
  # Prüft, ob der Klassenname die Zeichenfolgen "wies", "weid" oder "grünland" enthält. Falls ja, wird die Klasse als Dauergrünland eingefärbt.
  if (grepl("wies|weid|grünland", name, ignore.case = TRUE)) {
    return(farben_gruppen["Dauergruenland"])}
  # Falls keine der Bedingungen zutrifft, wird der Klasse die Farbe für "Sonstige" zugeordnet. Beispiele sind Wald oder Strassen.
  return(farben_gruppen["Sonstige"])}

# Farben für alle vorkommenden Klassen bestimmen
# vapply() geht alle Elemente des Vektors klassen_ohne_na einzeln durch.
# Für jede Klasse wird die Funktion farbe_zuordnen() ausgeführt und die passende Farbe zurückgegeben.
# character(1) legt fest, dass die Funktion für jede Klasse genau einen Textwert (HEX-Farbcode) liefern muss.
# USE.NAMES = FALSE verhindert, dass automatisch die Namen der Eingabewerte übernommen werden.
farben <- vapply(klassen_ohne_na, farbe_zuordnen, character(1), USE.NAMES = FALSE)

# Klassennamen den Farben zuordnen
# names() weist den Farben die jeweiligen Klassennamen aus klassen_ohne_na zu.
# Mehrere Klassen können dieselbe Farbe besitzen, bleiben aber als einzelne Einträge erhalten.
names(farben) <- klassen_ohne_na

# Fehlende Daten ergänzen
# Der Farbvektor wird um den Eintrag "Keine Daten" erweitert und diesem die graue Farbe zugeordnet.
# Dadurch werden fehlende Klassifikationswerte im Diagramm grau dargestellt.
farben["Keine Daten"] <- farben_gruppen["Keine Daten"]

# Beschriftungen für die Legende
legenden_labels <- sapply( # mit sapply() wird für jede Klasse die passende Legendenbeschriftung erstellt
  names(farben),
  function(x) { # x = Variable, die jeweils den Klassennamen enthält -> für jeden Wert prüft die Funktion, welche Beschriftung erstellt werden soll
    
    if (x == "Keine Daten") {
      return("Keine Daten")}
    # Falls x den Wert "Keine Daten" hat, werden die nachfolgenden Bedingungen nicht mehr geprüft.
    
    # Dieser Abschnitt wird nur ausgeführt, wenn die Klasse zur Arealstatistik mit 72 Klassen gehört.
    if (startsWith(x, "AS18_72_")) { # prüft ob ein Wert mit der Zeichenhreihenfolge "AS18_72_" beginnt -> falls True wird der if () Block ausgeführt
      nr <- sub("AS18_72_", "", x) # sub(Suchmuster, Ersatz, Text) ersetzt einen Teil -> so bleibt nur die Klassennummer übrig
      name <- unname(namen_as72[nr]) # mit namen_as72[...] wird ensprechender eintrag gesucht und dann mit unname(...) der name des Vektorelements entfernt
      
      if (!is.na(name)) { # hier wird geprüft ob ein Klassenname gefunden wurde (wenn is.na(name) = True -> ist kein wert vorhanden, das ! kehrt das dann um)
        return(paste0("AS18_72: ", nr, " – ", name))}} # hier wird dann die vollständige Beschrfitunt erstellt
    
    # Dieser Abschnitt wird nur ausgeführt, wenn die Klasse zur Arealstatistik mit 27 Klassen gehört (wie es funktioniert siehe oben)
    if (startsWith(x, "AS18_27_")) {
      nr <- sub("AS18_27_", "", x)
      name <- unname(namen_as27[nr])
      
      if (!is.na(name)) {
        return(paste0("AS18_27: ", nr, " – ", name))}}
    
    # Dieser Abschnitt wird nur ausgeführt, wenn die Klasse zur BLW Klassen gehört (wie es funktioniert siehe oben)
    if (startsWith(x, "BLW_")) {
      nr <- sub("BLW_", "", x)
      name <- unname(namen_blw[nr])
      
      if (!is.na(name)) {
        return(paste0("BLW: ", nr, " – ", name))}}
    
    return(x)}) # Diese Anweisung wird ausgeführt, wenn keine der vorherigen Bedingungen eine Beschriftung zurückgegeben hat

# Diagramm erstellen
ggplot(
  plot_daten, # Daten die für den Plott verwendet werden sollen
  aes(x = jahr, y = y, fill = farbklasse)) + # definition der Achsen -> x-Achse Jahre, y-Achse y-Wert, gefüllt wird das ganze mit den Werten vom Attribut Farbklasse
  geom_tile(width = 1, height = 0.85, colour = "white", linewidth = 0.2 ) + # geometrie = Tile
  # Klassennummern in den Balken
  geom_text(aes(label = beschriftung), size = 2.5, colour = "black") +
  # X-Achse: Jahre
  scale_x_continuous(breaks = jahre, limits = c(2016.5, 2025.5), expand = c(0, 0)) +
  # Y-Achse: RELI-Punktnummern
  scale_y_reverse(breaks = (seq_len(nrow(punkte)) - 1) * 4 + 2, labels = punkte$RELI, expand = expansion(add = 0.5)) +
  # Legende mit Klassennamen
  scale_fill_manual(name = "Klassifikation", values = farben, breaks = names(farben), labels = legenden_labels, guide = guide_legend(ncol = 1, direction = "vertical")) +
  labs( # Randbeschriftungen wie Titel, Achsenbeschriftungen, etc.
    title = "Vergleich Arealstatistik und Kulturflächen",
    x = "Jahr",
    y = "Punktnummer",
    fill = "Klasse") +
  theme_minimal() + 
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(
      angle = 45,
      hjust = 1),
    legend.position = "right",
    legend.title = element_text(
      face = "bold",
      size = 11),
    legend.text = element_text(
      size = 9))


