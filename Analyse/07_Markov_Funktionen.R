markov_rueckwaerts <-
function(blw_code, matrix) {
  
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
markov_prognose <-
function(blw_code, matrix, top_n = 3) {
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
markov_unsicherheit <-
function(blw_code, matrix) {
  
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
