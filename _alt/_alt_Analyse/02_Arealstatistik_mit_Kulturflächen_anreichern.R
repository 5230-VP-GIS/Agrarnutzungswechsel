# Kulturflächen-Attribute auf die Punkte der Arealstatistik übertragen (Kanton Zürich).
# Ergebnis: eine Zeile pro Arealstatistik-Punkt, alle Arealstatistik-Spalten plus je
# Jahr {jahr}_gis_nr, {jahr}_blw_nr, {jahr}_blw_name, {jahr}_Erscheinung, {jahr}_Dauer und
# {jahr}_Fruchtfolge (alle vier über blw_nr aus Kulturflaechen_Nutzungskategorien_zugeordnet.csv) sowie anz_Jahre_Kulturfläche (Anzahl Jahre in einer
# Kulturfläche) und mind_einmal_kulturflaeche
# (TRUE = Punkt lag in mindestens einem Jahr in einer Kulturfläche).
#
# Die Punkte werden jedes Jahr mit den Originalflächen genau dieses Jahres verschnitten,
# nicht mit Kulturflaechen_aggregiert.gpkg. Dort hat jede gis_nr nur die Geometrie ihres
# neusten Jahres. Hat sich eine Fläche verändert, läge der Punkt in einem früheren Jahr
# scheinbar auf NULL, obwohl er damals in einer anderen Fläche lag. Die gis_nr eines
# Punktes kann deshalb von Jahr zu Jahr wechseln.
#
# NA = Der Punkt lag in diesem Jahr in keiner erfassten Fläche. Das kann auch heissen,
# dass die Gemeinde noch nicht erfasst war (siehe Kulturflächen_einführung_Gemeinde.R).
#
# Liegt ein Punkt in mehreren Flächen, zählt eine Hauptnutzung vor einer überlagernden
# Nutzung und danach die grössere Fläche. Auch Flächen, die über die Kantonsgrenze
# hinausragen, werden berücksichtigt, wenn der Punkt selbst im Kanton liegt.

library(sf)

pfad_areal <- here::here("data", "Arealstatistik_gesamt_2056.gpkg") # aus 01_Arealstatistik_aufbereiten.R
pfad_kultur <- here::here("data", "Landwirtschaftliche_Kulturflachen_-Archiv-_-OGD.gpkg")
pfad_grenzen <- here::here("data", "swissBOUNDARIES3D_1_5_LV95_LN02.gpkg")
pfad_klassen <- here::here("Analyse", "Kulturflaechen_Nutzungskategorien_zugeordnet.csv")
pfad_ausgabe <- here::here("data", "Arealstatistik_Kulturflaechen.gpkg")

layer <- grep("^lw_nutzungsflaechen_[0-9]{4}_f$", st_layers(pfad_kultur)$name, value = TRUE)
jahre <- sort(as.integer(gsub("[^0-9]", "", layer)))

klassen <- read.csv2(pfad_klassen, fileEncoding = "UTF-8-BOM", colClasses = "character")
klassen$blw_nr <- as.integer(klassen$blw_nr)
stopifnot(!anyNA(klassen$blw_nr), !anyDuplicated(klassen$blw_nr))
ueberlagernd <- klassen$blw_nr[grepl("überlagern", klassen$Erscheinung)]
stopifnot(length(ueberlagernd) > 0)

print("script running...")

# Arealstatistik-Punkte im Kanton ---------------------------------------------------
kanton <- st_read(
  pfad_grenzen,
  query = "SELECT * FROM tlm_kantonsgebiet WHERE kantonsnummer = 1",
  quiet = TRUE
)
stopifnot(nrow(kanton) > 0)
kanton <- st_union(st_geometry(st_zm(kanton)))

punkte <- st_read(pfad_areal, wkt_filter = st_as_text(st_as_sfc(st_bbox(kanton))), quiet = TRUE)
stopifnot(st_crs(punkte) == st_crs(kanton), !anyDuplicated(punkte$RELI))
punkte <- punkte[lengths(st_intersects(punkte, kanton)) > 0, ]
cat(sprintf("%d Arealstatistik-Punkte im Kanton\n", nrow(punkte)))

# Verschneidung pro Jahr --------------------------------------------------------------
kontrolle <- list()

for (jahr in jahre) {
  # Einzelne Layer enthalten Kurvengeometrien; deshalb in lineare Geometrien umwandeln.
  temp <- tempfile(fileext = ".gpkg")
  gdal_utils(
    "vectortranslate", pfad_kultur, temp,
    options = c(
      "-select", "gis_nr,blw_nr", "-nlt", "CONVERT_TO_LINEAR",
      sprintf("lw_nutzungsflaechen_%d_f", jahr)
    )
  )
  f <- st_read(temp, quiet = TRUE)
  unlink(temp)
  stopifnot(st_crs(f) == st_crs(punkte))

  treffer <- st_intersects(punkte, f)

  # Bei mehreren Treffern die massgebende Fläche bestimmen
  flaeche <- as.numeric(st_area(f))
  ist_ueberlagernd <- as.integer(f$blw_nr) %in% ueberlagernd
  auswahl <- rep(NA_integer_, length(treffer))
  anzahl <- lengths(treffer)
  auswahl[anzahl == 1] <- unlist(treffer[anzahl == 1])
  auswahl[anzahl > 1] <- vapply(treffer[anzahl > 1], function(t) {
    t[order(ist_ueberlagernd[t], -flaeche[t])[1]]
  }, integer(1))

  punkte[[paste0(jahr, "_gis_nr")]] <- f$gis_nr[auswahl]
  punkte[[paste0(jahr, "_blw_nr")]] <- f$blw_nr[auswahl]

  # Kategorien aus der Zuordnungstabelle über blw_nr anhängen
  k <- match(as.integer(f$blw_nr[auswahl]), klassen$blw_nr)
  fehlend <- unique(f$blw_nr[auswahl][!is.na(auswahl) & is.na(k)])
  if (length(fehlend) > 0) {
    warning(sprintf("%d: blw_nr ohne Zuordnung: %s", jahr, paste(fehlend, collapse = ", ")))
  }
  for (attr in c("blw_name", "Erscheinung", "Dauer", "Fruchtfolge")) {
    werte <- klassen[[attr]][k]
    werte[werte == ""] <- NA
    punkte[[paste0(jahr, "_", attr)]] <- werte
  }

  kontrolle[[as.character(jahr)]] <- data.frame(
    jahr = jahr, flaechen = nrow(f), punkte_mit_flaeche = sum(anzahl > 0),
    punkte_mit_mehreren = sum(anzahl > 1)
  )
  cat(sprintf("%d: %d Punkte in Flächen\n", jahr, sum(anzahl > 0)))
}

# Kontrolle und Speichern -------------------------------------------------------------
print(do.call(rbind, kontrolle), row.names = FALSE)

gis_spalten <- paste0(jahre, "_gis_nr")
verschiedene <- apply(st_drop_geometry(punkte)[gis_spalten], 1, function(x) length(unique(x[!is.na(x)])))
cat("Punkte nach Anzahl verschiedener gis_nr über die Jahre:\n")
print(table(verschiedene))

punkte$mind_einmal_kulturflaeche <- verschiedene > 0

# Anzahl Jahre, in denen der Punkt in einer Kulturfläche lag
punkte$anz_Jahre_Kulturfläche <- rowSums(!is.na(st_drop_geometry(punkte)[gis_spalten]))
cat("Punkte nach Anzahl Jahre in einer Kulturfläche:
")
print(table(punkte$anz_Jahre_Kulturfläche))
cat(sprintf("Mindestens einmal Kulturfläche: %d Punkte
", sum(punkte$mind_einmal_kulturflaeche)))

st_write(punkte, pfad_ausgabe, delete_dsn = TRUE, quiet = TRUE)
cat(sprintf("Gespeichert: %s\n", pfad_ausgabe))
