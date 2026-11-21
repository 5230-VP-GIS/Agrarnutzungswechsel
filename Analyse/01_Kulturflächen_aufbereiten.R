# Kulturflächen aller Jahre pro gis_nr zusammenfassen:
# Eine Zeile pro gis_nr, je Jahr die Spalten {jahr}_blw_nr, {jahr}_blw_name und
# {jahr}_farm_id (Betriebsnummer, kann zwischen den Jahren wechseln).
# NA = gis_nr war in diesem Jahr nicht erfasst.
#
# Pro Jahr werden nur Flächen berücksichtigt, die vollständig im Kanton Zürich
# liegen (st_within); Flächen auf der Kantonsgrenze fallen also ebenfalls weg.
#
# gis_nr ist pro Jahr eindeutig. Die Geometrie stammt aus dem neusten Jahr, in
# dem die gis_nr vorkommt; alle übrigen Attribute werden verworfen.

library(sf)

pfad_kultur <- here::here("data", "Landwirtschaftliche_Kulturflachen_-Archiv-_-OGD.gpkg")
pfad_grenzen <- here::here("data", "swissBOUNDARIES3D_1_5_LV95_LN02.gpkg")
pfad_ausgabe <- here::here("data", "Kulturflaechen_aggregiert.gpkg")

layer <- grep("^lw_nutzungsflaechen_[0-9]{4}_f$", st_layers(pfad_kultur)$name, value = TRUE)
jahre <- sort(as.integer(gsub("[^0-9]", "", layer)), decreasing = TRUE)

cat("running script...\n")

# Kantonsgrenze -------------------------------------------------------------------
kanton <- st_read(
  pfad_grenzen,
  query = "SELECT * FROM tlm_kantonsgebiet WHERE kantonsnummer = 1",
  quiet = TRUE
)
stopifnot(nrow(kanton) > 0)
kanton <- st_union(st_geometry(st_zm(kanton)))

# Einlesen, neustes Jahr zuerst ---------------------------------------------------
daten <- list()
geometrien <- list()

for (jahr in jahre) {
  # Einzelne Layer enthalten Kurvengeometrien, die st_within nicht verarbeiten
  # kann. Deshalb über eine temporäre Datei in lineare Geometrien umwandeln.
  temp <- tempfile(fileext = ".gpkg")
  gdal_utils(
    "vectortranslate", pfad_kultur, temp,
    options = c(
      "-select", "gis_nr,blw_nr,blw_name,farm_id","-nlt", "CONVERT_TO_LINEAR",
      sprintf("lw_nutzungsflaechen_%d_f", jahr)
    )
  )
  d <- st_read(temp, quiet = TRUE)
  unlink(temp)
  stopifnot(!anyDuplicated(d$gis_nr), st_crs(d) == st_crs(kanton))

  im_kanton <- lengths(st_within(d, kanton)) > 0
  cat(sprintf("%d: %d von %d Flächen ausserhalb ausgeschlossen
", jahr, sum(!im_kanton), nrow(d)))
  d <- d[im_kanton, ]


  bekannt <- unlist(lapply(geometrien, function(g) g$gis_nr))
  geometrien[[as.character(jahr)]] <- d[!d$gis_nr %in% bekannt, "gis_nr"]
  daten[[as.character(jahr)]] <- st_drop_geometry(d)
}

# Zusammenführen ------------------------------------------------------------------
ergebnis <- do.call(rbind, geometrien)
rownames(ergebnis) <- NULL

for (jahr in sort(jahre)) {
  d <- daten[[as.character(jahr)]]
  zeile <- match(ergebnis$gis_nr, d$gis_nr)
  ergebnis[[paste0(jahr, "_blw_nr")]] <- d$blw_nr[zeile]
  ergebnis[[paste0(jahr, "_blw_name")]] <- d$blw_name[zeile]
  ergebnis[[paste0(jahr, "_farm_id")]] <- d$farm_id[zeile]
}

# Kontrolle und Speichern ---------------------------------------------------------
stopifnot(!anyDuplicated(ergebnis$gis_nr))
for (jahr in jahre) {
  stopifnot(sum(!is.na(match(ergebnis$gis_nr, daten[[as.character(jahr)]]$gis_nr))) ==
    nrow(daten[[as.character(jahr)]]))
}
cat(sprintf("%d gis_nr aus %d Jahren\n", nrow(ergebnis), length(jahre)))

st_write(ergebnis, pfad_ausgabe, delete_dsn = TRUE, quiet = TRUE)
