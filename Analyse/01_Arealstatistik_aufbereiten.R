# Arealstatistik-Zeitreihe und aktuelle Arealstatistik zu einem Datensatz zusammenführen.
#
# Eingabe:
#   data/arealstatistik-zeitreihe_2056.gpkg (Layer arealstatistik_all)
#     Alle Erhebungen 1979/85, 1992/97, 2004/09, 2013/18 und 2020/25 als Spalten
#     FJ{yy}, AS{yy}_{n}, LC{yy}_{n}, LU{yy}_{n}. Die Erhebung 2020/25 ist noch nicht
#     abgeschlossen; für die noch nicht erhobenen Punkte ist sie NA.
#   data/arealstatistik_2056.gpkg (Layer arealstatistik_current)
#     Pro Punkt der aktuellste Stand (FJ, AS_{n}, LC_{n}, LU_{n}), also 2020/25 wo
#     vorhanden, sonst 2013/18.
#
# Ausgabe:
#   data/Arealstatistik_gesamt_2056.gpkg (Layer arealstatistik_gesamt)
#     Eine Zeile pro Punkt (RELI) mit allen Spalten der Zeitreihe plus dem aktuellen Stand
#     als FJakt, ASakt_{n}, LCakt_{n}, LUakt_{n} und ERHEBUNG_akt (25 oder 18 = aus
#     welcher Erhebung der aktuelle Stand stammt).
#
# Das Skript prüft, dass beide Datensätze dieselben Punkte enthalten, dass die gemeinsamen
# Spalten übereinstimmen und dass der aktuelle Stand tatsächlich der Erhebung 2020/25 bzw.
# 2013/18 entspricht. Weicht etwas ab, bricht es mit einer Fehlermeldung ab.

library(sf)

pfad_zeitreihe <- "data/arealstatistik-zeitreihe_2056.gpkg"
pfad_aktuell <- "data/arealstatistik_2056.gpkg"
pfad_ausgabe <- "data/Arealstatistik_gesamt_2056.gpkg"
layer_ausgabe <- "arealstatistik_gesamt"

# Daten einlesen ---------------------------------------------------------------------
layer_zeitreihe <- st_layers(pfad_zeitreihe)$name[1]
layer_aktuell <- st_layers(pfad_aktuell)$name[1]

zeitreihe <- st_read(pfad_zeitreihe, layer = layer_zeitreihe, quiet = TRUE)
# Geometrie des aktuellen Datensatzes wird nicht gebraucht (identische Punkte).
aktuell <- st_drop_geometry(st_read(
  pfad_aktuell,
  query = sprintf('SELECT * FROM "%s"', layer_aktuell),
  quiet = TRUE
))

cat(sprintf("Zeitreihe: %d Punkte, %d Spalten\n", nrow(zeitreihe), ncol(zeitreihe)))
cat(sprintf("Aktuell:   %d Punkte, %d Spalten\n", nrow(aktuell), ncol(aktuell)))

stopifnot(
  st_crs(zeitreihe)$epsg == 2056,
  !anyDuplicated(zeitreihe$RELI),
  !anyDuplicated(aktuell$RELI),
  nrow(zeitreihe) == nrow(aktuell),
  setequal(zeitreihe$RELI, aktuell$RELI)
)

# Aktuellen Datensatz in die Reihenfolge der Zeitreihe bringen
aktuell <- aktuell[match(zeitreihe$RELI, aktuell$RELI), ]

gleich <- function(x, y) all((x == y) | (is.na(x) & is.na(y)), na.rm = TRUE) &&
  all(is.na(x) == is.na(y))

# Gemeinsame Spalten müssen übereinstimmen --------------------------------------------
gemeinsam <- intersect(names(aktuell), names(st_drop_geometry(zeitreihe)))
for (sp in gemeinsam) {
  if (!gleich(zeitreihe[[sp]], aktuell[[sp]])) stop("Spalte ", sp, " unterscheidet sich.")
}
cat("Gemeinsame Spalten identisch:", paste(gemeinsam, collapse = ", "), "\n")

# Aktuellen Stand mit Erhebung 2020/25 bzw. 2013/18 abgleichen -------------------------
merkmale <- grep("^(AS|LC|LU)_[0-9]+$", names(aktuell), value = TRUE)
ist_25 <- !is.na(zeitreihe$FJ25)

for (sp in c("FJ", merkmale)) {
  sp_25 <- sub("^([A-Z]+)", "\\125", sp)
  sp_18 <- sub("^([A-Z]+)", "\\118", sp)
  stopifnot(sp_25 %in% names(zeitreihe), sp_18 %in% names(zeitreihe))
  erwartet <- ifelse(ist_25, zeitreihe[[sp_25]], zeitreihe[[sp_18]])
  if (!gleich(aktuell[[sp]], erwartet)) {
    stop("Aktueller Stand in ", sp, " entspricht nicht Erhebung 2020/25 bzw. 2013/18.")
  }
}
cat(sprintf(
  "Aktueller Stand: %d Punkte aus Erhebung 2020/25, %d aus 2013/18\n",
  sum(ist_25), sum(!ist_25)
))

# Zusammenführen ----------------------------------------------------------------------
neu <- aktuell[, c("FJ", merkmale)]
names(neu) <- sub("^([A-Z]+)", "\\1akt", names(neu))
neu$ERHEBUNG_akt <- ifelse(ist_25, 25L, 18L)

gesamt <- st_sf(
  cbind(st_drop_geometry(zeitreihe), neu),
  geometry = st_geometry(zeitreihe)
)
stopifnot(nrow(gesamt) == nrow(zeitreihe), identical(gesamt$RELI, zeitreihe$RELI))

cat(sprintf("Gesamt: %d Punkte, %d Spalten\n", nrow(gesamt), ncol(gesamt) - 1))

# Speichern ---------------------------------------------------------------------------
st_write(gesamt, pfad_ausgabe, layer = layer_ausgabe, delete_dsn = TRUE, quiet = TRUE)
cat("Gespeichert:", pfad_ausgabe, "\n")
