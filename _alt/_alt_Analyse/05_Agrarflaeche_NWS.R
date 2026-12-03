# Landwirtschaftlich genutzte Fläche (ohne Wald) im Untersuchungsgebiet Basel-Landschaft,
# Basel-Stadt und Solothurn, einmal nach Arealstatistik und einmal nach den
# landwirtschaftlichen Nutzungsflächen. Die drei Kantone werden als ein Gebiet
# ausgewertet und nicht separat ausgewiesen.
#
# Eingabe:
#   data/Arealstatistik_gesamt_2056.gpkg (aus 01_Arealstatistik_aufbereiten.R)
#     Aktueller Stand ASakt_4 / ASakt_17. Im Gebiet stammen alle Punkte aus der
#     Erhebung 2020/25 mit Flugjahr 2024 (wird geprüft). Ein Punkt entspricht 1 ha.
#   data/Nutzungsflaechen_NWS_2056.gpkg (aus 01_Nutzungsflaechen_NWS_aufbereiten.R)
#     Nutzungsflächen der Direktzahlungen im Gebiet BL/BS/SO, Bezugsjahr 2025 (Flächen
#     von JU-Betrieben 2026). Enthält auch Flächen von Betrieben aus AG, BE, JU und LU,
#     die im Gebiet liegen (kanton = Kanton des Betriebs).
#     Eine Fläche ist enthalten, wenn ihr innerer Punkt im Gebiet liegt.
#   data/swissBOUNDARIES3D_1_5_LV95_LN02.gpkg (Kantonsgrenzen, zum Gebiet vereinigt)
#
# Abgrenzung "Agrarfläche ohne Wald":
#   Arealstatistik: Hauptbereich AS_4 = 2 (Landwirtschaftsflächen), also AS_17 = 6–9
#     (Obst-, Reb- und Gartenbau, Ackerland, Naturwiesen/Heimweiden, Alpwirtschaft).
#     Wald und Gehölze (AS_4 = 3) sind damit ausgeschlossen.
#   Nutzungsflächen: nur Hauptnutzungen (ist_ueberlagernd = FALSE). Überlagernde Elemente
#     wie Hochstamm-Feldobstbäume liegen auf einer Hauptnutzung und würden doppelt
#     gezählt. Wald (blw_nr 901) wird ausgeschlossen. Getrennt ausgewiesen werden
#       LN = landwirtschaftliche Nutzfläche (blw_nr 500–898),
#       Sömmerung = Sömmerungsweiden (930),
#       übrige = Flächen ausserhalb LN ohne Wald (902–998, z. B. Hausgärten,
#                unproduktive Flächen).
#     Als Agrarfläche zählt LN + Sömmerung; dies entspricht inhaltlich am ehesten
#     dem Hauptbereich Landwirtschaft der Arealstatistik.
#   Punkte auf Agrarflächen: Arealstatistik-Punkte (alle Hauptbereiche), die in einer
#     Agrarfläche der Nutzungsflächen (LN + Sömmerung) liegen, je Punkt 1 ha. Sie werden
#     zusätzlich nach ihrem Hauptbereich AS_4 aufgeschlüsselt (Siedlung, Landwirtschaft,
#     Wald/Gehölze, unproduktiv).
#
# Die Nutzungsflächen werden mit der Gebietsgrenze verschnitten; Flächen ausserhalb
# des Gebiets fallen weg. Einzelne Flächen überlappen sich (z. B. grenznahe Flächen,
# die von zwei Kantonen erfasst sind); damit nichts doppelt zählt, wird pro Kategorie
# die vereinigte Fläche (st_union) gemessen.
#
# Ausgabe:
#   Analyse/Agrarflaeche_Kantone/Agrarflaeche_BL_BS_SO.csv
#   Analyse/Agrarflaeche_Kantone/Nutzungsflaechen_Kategorien_BL_BS_SO.csv
#   Analyse/Agrarflaeche_Kantone/Signifikanztest_BL_BS_SO.csv
#   Analyse/Agrarflaeche_Kantone/Nutzungsflaechen_Betriebskanton_BL_BS_SO.csv

library(sf)

pfad_areal <- here::here("data", "Arealstatistik_gesamt_2056.gpkg") # aus 01_Arealstatistik_aufbereiten.R
pfad_nutzung <- here::here("data", "Nutzungsflaechen_NWS_2056.gpkg") # aus 01_Nutzungsflaechen_NWS_aufbereiten.R
pfad_grenzen <- here::here("data", "swissBOUNDARIES3D_1_5_LV95_LN02.gpkg")
pfad_ausgabe <- here::here("Analyse", "Agrarflaeche_Kantone")

kantone <- c("Basel-Landschaft" = 13, "Basel-Stadt" = 12, "Solothurn" = 11)
jahr_areal <- 2024
jahr_nutzung <- 2025 # Flächen von JU-Betrieben: 2026

sf_use_s2(FALSE) # Koordinaten in LV95, planare Geometrie

dir.create(pfad_ausgabe, showWarnings = FALSE)

# Untersuchungsgebiet ---------------------------------------------------------------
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
gebietsflaeche_ha <- as.numeric(st_area(gebiet)) / 1e4

# 1. Arealstatistik -----------------------------------------------------------------
punkte <- st_read(
  pfad_areal,
  query = "SELECT RELI, FJakt, ERHEBUNG_akt, ASakt_4, ASakt_17, geom FROM arealstatistik_gesamt",
  wkt_filter = st_as_text(st_as_sfc(st_bbox(gebiet))),
  quiet = TRUE
)
stopifnot(st_crs(punkte) == st_crs(gebiet), !anyDuplicated(punkte$RELI))
punkte <- punkte[lengths(st_intersects(punkte, gebiet)) > 0, ]

cat("Arealstatistik: Punkte im Gebiet nach Flugjahr\n")
print(table(punkte$FJakt))
if (any(punkte$FJakt != jahr_areal)) {
  warning(sprintf("Nicht alle Punkte stammen aus dem Flugjahr %d.", jahr_areal))
}

klassen_17 <- c(
  "6" = "Obst-, Reb- und Gartenbau", "7" = "Ackerland",
  "8" = "Naturwiesen, Heimweiden", "9" = "Alpwirtschaftsflächen"
)
areal <- list(
  punkte_total = nrow(punkte),
  areal_landwirtschaft_ha = sum(punkte$ASakt_4 == 2)
)
for (k in names(klassen_17)) {
  areal[[paste0("areal_", klassen_17[[k]], "_ha")]] <- sum(punkte$ASakt_17 == as.integer(k))
}
# Kontrolle: AS_17 = 6–9 entspricht genau AS_4 = 2
stopifnot(areal$areal_landwirtschaft_ha == sum(unlist(areal[paste0("areal_", klassen_17, "_ha")])))

# 2. Nutzungsflächen ----------------------------------------------------------------
nutzung <- st_read(pfad_nutzung, layer = "nutzungsflaechen", quiet = TRUE)
stopifnot(st_crs(nutzung) == st_crs(gebiet), !anyDuplicated(nutzung$gis_nr))
cat("\nNutzungsflächen nach Kanton des Betriebs und Überlagerung:\n")
print(table(kanton = nutzung$kanton, ueberlagernd = nutzung$ist_ueberlagernd))

nutzung <- nutzung[!nutzung$ist_ueberlagernd, ]
code <- as.integer(nutzung$blw_nr)
stopifnot(!anyNA(code))
nutzung$kategorie <- ifelse(code == 901, "Wald",
  ifelse(code < 900, "LN",
    ifelse(code == 930, "Sömmerung", "übrige ausserhalb LN")
  )
)
nutzung <- st_make_valid(nutzung)

# Verschneidung mit dem Gebiet und vereinigte Fläche pro Kategorie
schnitt <- st_intersection(nutzung[, c("kategorie", "kanton")], gebiet)
kategorien <- c("LN", "Sömmerung", "übrige ausserhalb LN", "Wald")
nutzung_ha <- data.frame(kategorie = kategorien, summe_ha = NA_real_, flaeche_ha = NA_real_)
for (i in seq_along(kategorien)) {
  g <- st_geometry(schnitt)[schnitt$kategorie == kategorien[i]]
  nutzung_ha$summe_ha[i] <- sum(as.numeric(st_area(g))) / 1e4
  nutzung_ha$flaeche_ha[i] <- if (length(g) == 0) 0 else as.numeric(st_area(st_union(g))) / 1e4
}
nutzung_ha$doppelt_erfasst_ha <- nutzung_ha$summe_ha - nutzung_ha$flaeche_ha
cat("\nNutzungsflächen im Gebiet nach Kategorie (ha):\n")
print(cbind(nutzung_ha[1], round(nutzung_ha[2:4], 1)), row.names = FALSE)

# Beitrag der Betriebe nach Kanton zur Agrarfläche (LN + Sömmerung) im Gebiet
schnitt$ha <- as.numeric(st_area(schnitt)) / 1e4
ist_agrar <- schnitt$kategorie %in% c("LN", "Sömmerung")
beitrag <- aggregate(ha ~ kanton, st_drop_geometry(schnitt)[ist_agrar, ], sum)
beitrag$bezugsjahr <- ifelse(beitrag$kanton == "JU", 2026L, jahr_nutzung)
beitrag <- beitrag[order(-beitrag$ha), ]
cat("\nAgrarfläche (LN + Sömmerung) im Gebiet nach Kanton des Betriebs, vor Vereinigung (ha):\n")
print(transform(beitrag, ha = round(ha, 1)), row.names = FALSE)

# 3. Arealstatistik-Punkte auf Agrarflächen ------------------------------------------
agrar <- nutzung[nutzung$kategorie %in% c("LN", "Sömmerung"), ]
punkte$auf_agrarflaeche <- lengths(st_intersects(punkte, agrar)) > 0

hauptbereiche <- c(
  "1" = "Siedlung", "2" = "Landwirtschaft", "3" = "Wald_Gehoelze", "4" = "unproduktiv"
)
auf_agrar <- punkte[punkte$auf_agrarflaeche, ]
punkte_agrar <- list(punkte_agrarflaeche_ha = nrow(auf_agrar))
for (k in names(hauptbereiche)) {
  punkte_agrar[[paste0("punkte_agrarflaeche_AS_", hauptbereiche[[k]], "_ha")]] <-
    sum(auf_agrar$ASakt_4 == as.integer(k))
}
stopifnot(punkte_agrar$punkte_agrarflaeche_ha ==
  sum(unlist(punkte_agrar[paste0("punkte_agrarflaeche_AS_", hauptbereiche, "_ha")])))

cat("\nArealstatistik-Punkte auf Agrarflächen nach Hauptbereich AS_4:\n")
print(table(AS_4 = factor(auf_agrar$ASakt_4, names(hauptbereiche), hauptbereiche)))

# 4. Vergleich ----------------------------------------------------------------------
nutzung_breit <- setNames(as.list(nutzung_ha$flaeche_ha), paste0("nutzung_", kategorien, "_ha"))
ergebnis <- data.frame(
  gebiet = "BL, BS, SO", gebietsflaeche_ha = gebietsflaeche_ha,
  areal, nutzung_breit, punkte_agrar, check.names = FALSE
)
ergebnis$nutzung_agrarflaeche_ha <- ergebnis$nutzung_LN_ha + ergebnis$`nutzung_Sömmerung_ha`
ergebnis$anteil_areal <- ergebnis$areal_landwirtschaft_ha / ergebnis$punkte_total
ergebnis$anteil_nutzung <- ergebnis$nutzung_agrarflaeche_ha / ergebnis$gebietsflaeche_ha
ergebnis$anteil_punkte_agrarflaeche <- ergebnis$punkte_agrarflaeche_ha / ergebnis$punkte_total
ergebnis$differenz_ha <- ergebnis$nutzung_agrarflaeche_ha - ergebnis$areal_landwirtschaft_ha

cat(sprintf(
  "\nAgrarfläche ohne Wald in BL, BS, SO: Arealstatistik (Flugjahr %d) vs. Nutzungsflächen (%d)\n",
  jahr_areal, jahr_nutzung
))
print(data.frame(
  Abgrenzung = c(
    "Arealstatistik, Hauptbereich Landwirtschaft",
    "Nutzungsflächen, LN + Sömmerung",
    "Arealstatistik-Punkte auf Nutzungsflächen"
  ),
  Flaeche_ha = round(c(
    ergebnis$areal_landwirtschaft_ha, ergebnis$nutzung_agrarflaeche_ha, ergebnis$punkte_agrarflaeche_ha
  )),
  Anteil_Gebiet = sprintf("%.1f %%", 100 * c(
    ergebnis$anteil_areal, ergebnis$anteil_nutzung, ergebnis$anteil_punkte_agrarflaeche
  ))
), row.names = FALSE)

# 5. Signifikanztest: Unterscheiden sich die Flächensummen? --------------------------
# Die Arealstatistik ist eine Stichprobe (1 Punkt pro ha), die Nutzungsflächen sind
# eine Vollerhebung. Getestet wird mit einem exakten Binomialtest, ob der Anteil der
# Stichprobenpunkte mit dem Flächenanteil der Nutzungsflächen am Gebiet vereinbar ist
# (H0: Anteil Arealstatistik = Anteil Nutzungsflächen).
#   a) Arealstatistik Hauptbereich Landwirtschaft vs. Nutzungsflächen:
#      Stichprobenfehler UND Definitions-/Zeitunterschied (2024 vs. 2025).
#   b) Punkte auf Nutzungsflächen vs. Nutzungsflächen: gleiche Definition, nur
#      Stichprobenfehler; dient als Kontrolle, dass das Punktraster die Fläche trifft.
# Die Varianzformel geht von unabhängigen Punkten aus. Beim systematischen Raster
# ist die tatsächliche Stichprobenvarianz in der Regel kleiner; Konfidenzintervall
# und p-Wert sind deshalb eher konservativ. Bei n > 100'000 wird allerdings schon
# ein kleiner Unterschied signifikant; die Differenz in ha ist mitzuberücksichtigen.
binomialtest <- function(name, treffer) {
  t <- binom.test(treffer, ergebnis$punkte_total, p = ergebnis$anteil_nutzung)
  data.frame(
    vergleich = name,
    punkte = treffer,
    n = ergebnis$punkte_total,
    schaetzung_ha = unname(t$estimate) * gebietsflaeche_ha,
    ki95_unten_ha = t$conf.int[1] * gebietsflaeche_ha,
    ki95_oben_ha = t$conf.int[2] * gebietsflaeche_ha,
    nutzungsflaechen_ha = ergebnis$nutzung_agrarflaeche_ha,
    differenz_ha = unname(t$estimate) * gebietsflaeche_ha - ergebnis$nutzung_agrarflaeche_ha,
    p_wert = t$p.value
  )
}
signifikanz <- rbind(
  binomialtest("Arealstatistik Landwirtschaft vs. Nutzungsflächen", ergebnis$areal_landwirtschaft_ha),
  binomialtest("Punkte auf Nutzungsflächen vs. Nutzungsflächen", ergebnis$punkte_agrarflaeche_ha)
)
signifikanz$signifikant_5pct <- signifikanz$p_wert < 0.05

cat("\nSignifikanztest (exakter Binomialtest, H0: Anteil Stichprobe = Anteil Nutzungsflächen):\n")
print(data.frame(
  Vergleich = signifikanz$vergleich,
  Schaetzung_ha = round(signifikanz$schaetzung_ha),
  KI95_ha = sprintf("%s–%s", round(signifikanz$ki95_unten_ha), round(signifikanz$ki95_oben_ha)),
  Nutzungsflaechen_ha = round(signifikanz$nutzungsflaechen_ha),
  Differenz_ha = round(signifikanz$differenz_ha),
  p_Wert = format.pval(signifikanz$p_wert, digits = 3, eps = 1e-16)
), row.names = FALSE)

# Speichern -------------------------------------------------------------------------
write.csv2(ergebnis, file.path(pfad_ausgabe, "Agrarflaeche_BL_BS_SO.csv"),
  row.names = FALSE, fileEncoding = "UTF-8"
)
write.csv2(nutzung_ha, file.path(pfad_ausgabe, "Nutzungsflaechen_Kategorien_BL_BS_SO.csv"),
  row.names = FALSE, fileEncoding = "UTF-8"
)
write.csv2(signifikanz, file.path(pfad_ausgabe, "Signifikanztest_BL_BS_SO.csv"),
  row.names = FALSE, fileEncoding = "UTF-8"
)
write.csv2(beitrag, file.path(pfad_ausgabe, "Nutzungsflaechen_Betriebskanton_BL_BS_SO.csv"),
  row.names = FALSE, fileEncoding = "UTF-8"
)
cat("Gespeichert:", pfad_ausgabe, "\n")
