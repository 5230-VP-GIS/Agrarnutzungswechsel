# Landwirtschaftliche Nutzungsflächen für das Gebiet Basel-Landschaft, Basel-Stadt und
# Solothurn aufbereiten.
#
# Eingabe:
#   data/lwb_nutzungsflaechen_v2_0_2056.gpkg  Modell v2: AG, Bezugsjahr 2025
#   data/lwb_nutzungsflaechen_v3_0_2056.gpkg  Modell v3: BE/BL/LU/SO 2025, JU 2026
#   data/swissBOUNDARIES3D_1_5_LV95_LN02.gpkg Kantonsgrenzen
#
# Ablauf:
#   1. v2 in die Struktur von v3 überführen. Beide Layer haben dieselben Attribute;
#      für vier Codes (851, 897, 898, 998) kürzt v2 die Bezeichnung ab, sie wird auf
#      den Wortlaut von v3 gesetzt. Die Codes 722, 848 und 951 sowie das Programm
#      psFbdInsectStripes gibt es nur in v2; sie bleiben unverändert.
#   2. v2 und v3 zusammenführen.
#   3. Räumlich auf das Gebiet BL/BS/SO filtern: Eine Fläche wird behalten, wenn ihr
#      innerer Punkt (st_point_on_surface) im Gebiet liegt. Die Geometrien werden nicht
#      verschnitten.
#   4. Attribute auswählen und umbenennen:
#        t_id -> gis_nr, lnf_code -> blw_nr, nutzung -> blw_name;
#        code_programm, programm, nutzungsidentifikator, ist_ueberlagernd, kanton
#        bleiben unverändert. Alle übrigen Attribute werden verworfen.
#
# Hinweise:
#   - kanton ist der Kanton des Betriebs, nicht der Lage. Im Gebiet kommen daher auch
#     Flächen von Betrieben aus AG, BE, JU und LU vor.
#   - Überlagernde Elemente (ist_ueberlagernd = TRUE, z. B. Hochstamm-Feldobstbäume)
#     liegen auf einer Hauptnutzung; beim Summieren von Flächen ausschliessen.
#
# Ausgabe:
#   data/Nutzungsflaechen_NWS_2056.gpkg (Layer nutzungsflaechen)

library(sf)

pfad_v2 <- here::here("data", "lwb_nutzungsflaechen_v2_0_2056.gpkg")
pfad_v3 <- here::here("data", "lwb_nutzungsflaechen_v3_0_2056.gpkg")
pfad_grenzen <- here::here("data", "swissBOUNDARIES3D_1_5_LV95_LN02.gpkg")
pfad_ausgabe <- here::here("data", "Nutzungsflaechen_NWS_2056.gpkg")
layer <- "nutzungsflaechen"

kantone <- c("Basel-Landschaft" = 13, "Basel-Stadt" = 12, "Solothurn" = 11)

attribute <- c( # neuer Name = alter Name
  gis_nr = "t_id",
  blw_nr = "lnf_code",
  blw_name = "nutzung",
  code_programm = "code_programm",
  programm = "programm",
  nutzungsidentifikator = "nutzungsidentifikator",
  ist_ueberlagernd = "ist_ueberlagernd",
  kanton = "kanton"
)

sf_use_s2(FALSE) # Koordinaten in LV95, planare Geometrie

# Einlesen ---------------------------------------------------------------------------
v2 <- st_read(pfad_v2, layer = layer, quiet = TRUE)
v3 <- st_read(pfad_v3, layer = layer, quiet = TRUE)
stopifnot(
  st_crs(v2) == st_crs(v3),
  setequal(names(st_drop_geometry(v2)), names(st_drop_geometry(v3)))
)

# 1. v2 in Struktur v3 überführen ---------------------------------------------------
bezeichnung_v3 <- c(
  "851" = "Streueflächen in der landwirtschaftlichen Nutzfläche",
  "897" = "Übrige Flächen innerhalb der landwirtschaftlichen Nutzfläche, beitragsberechtigt",
  "898" = "Übrige Flächen innerhalb der landwirtschaftlichen Nutzfläche, nicht beitragsberechtigt",
  "998" = "Übrige Flächen ausserhalb der landwirtschaftlichen Nutzfläche und Sömmerungsfläche"
)
idx <- as.character(v2$lnf_code) %in% names(bezeichnung_v3)
v2$nutzung[idx] <- bezeichnung_v3[as.character(v2$lnf_code[idx])]

# Prüfen: Codes, die in beiden Versionen vorkommen, haben dieselbe Bezeichnung
katalog_v2 <- unique(st_drop_geometry(v2)[, c("lnf_code", "nutzung")])
katalog_v3 <- unique(st_drop_geometry(v3)[, c("lnf_code", "nutzung")])
stopifnot(!anyDuplicated(katalog_v2$lnf_code), !anyDuplicated(katalog_v3$lnf_code))
vergleich <- merge(katalog_v2, katalog_v3, by = "lnf_code", suffixes = c("_v2", "_v3"))
stopifnot(all(vergleich$nutzung_v2 == vergleich$nutzung_v3))

# 2. Zusammenführen ------------------------------------------------------------------
st_geometry(v2) <- attr(v3, "sf_column") # gleicher Name der Geometriespalte
nutzungsflaechen <- rbind(v3, v2[, names(v3)])
stopifnot(!anyDuplicated(nutzungsflaechen$t_id))

# 3. Räumlich filtern ----------------------------------------------------------------
kt <- st_read(
  pfad_grenzen,
  query = sprintf(
    "SELECT * FROM tlm_kantonsgebiet WHERE kantonsnummer IN (%s)",
    paste(kantone, collapse = ",")
  ),
  quiet = TRUE
)
stopifnot(setequal(kt$kantonsnummer, kantone))
gebiet <- st_union(st_geometry(st_zm(kt)))
stopifnot(st_crs(gebiet) == st_crs(nutzungsflaechen))

innerer_punkt <- st_point_on_surface(st_geometry(nutzungsflaechen))
im_gebiet <- lengths(st_intersects(innerer_punkt, gebiet)) > 0
nutzungsflaechen <- nutzungsflaechen[im_gebiet, ]

# 4. Attribute auswählen und umbenennen ----------------------------------------------
daten <- setNames(st_drop_geometry(nutzungsflaechen)[attribute], names(attribute))
daten$gis_nr <- as.integer(daten$gis_nr) # sf liest t_id als double
nutzungsflaechen <- st_sf(daten, geom = st_geometry(nutzungsflaechen))

# Speichern --------------------------------------------------------------------------
st_write(nutzungsflaechen, pfad_ausgabe, layer = layer, delete_dsn = TRUE, quiet = TRUE)

print(table(kanton = nutzungsflaechen$kanton, ueberlagernd = nutzungsflaechen$ist_ueberlagernd))
