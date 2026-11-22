# 10_Rekonstruktion_2016.R
# Rekonstruktion der landwirtschaftlichen Nutzung im Jahr 2016
# mittels einer Markov-Kette erster Ordnung

library(sf)
library(dplyr)
library(tidyr)
library(ggplot2)
library(here)

# 1. Daten einlesen -------------------------------------
# Angereicherte Arealstatistik-Punkte einlesen
punkte <- st_read(here::here("data", "Arealstatistik_Kulturflaechen.gpkg"),quiet = TRUE)

# Vollständige Rückwärtsmatrix einlesen
matrix_rueckwaerts <- readRDS(here::here("Analyse","Uebergangsmatrizen","Matrix_rueckwaerts.rds"))

# Markov-Modellfunktionen einlesen
source(here::here("Analyse", "08_Markov_Funktionen.R"))

# Kulturartenklassifikation einlesen
klassen <- read.csv2(here::here("Analyse","Kulturflaechen_Nutzungskategorien_zugeordnet.csv"),
  fileEncoding = "UTF-8-BOM")

klassen$blw_nr <- as.integer(klassen$blw_nr)

# Dimension der Matrix kontrollieren
dim(matrix_rueckwaerts)

# 2. Geeignete Punkte auswählen -------------------------
relevante_kategorien <- c(
  "Acker",
  "Acker (Brache/Streifen)",
  "Grasland (Kunstwiese)",
  "Grasland",
  "Grasland (Streue)")

relevante_codes <- klassen |>
  filter(Erscheinung %in% relevante_kategorien) |>
  pull(blw_nr)

# Kulturcode vom Jahr 2017 übernehmen
punkte <- punkte |>
  mutate(
    Kultur_2017 = as.integer(X2017_blw_nr))

# Nur Punkte mit relevanter Kulturangabe 2017 auswählen
punkte_rekonstruktion <- punkte |>
  filter(
    !is.na(Kultur_2017),
    Kultur_2017 %in% relevante_codes)

# Anzahl aller AS-Punkte
nrow(punkte)

# Anzahl Punkte mit einer Kulturangabe 2017
sum(!is.na(punkte$Kultur_2017))

# Anzahl relevanter Punkte für die Rekonstruktion
nrow(punkte_rekonstruktion)

# Anzahl unterschiedlicher Kulturarten
n_distinct(punkte_rekonstruktion$Kultur_2017)

# Häufigkeit der Kulturarten im Jahr 2017
punkte_rekonstruktion |>
  st_drop_geometry() |>
  count(Kultur_2017, sort = TRUE) |>
  head(15)

# Kulturcodes mit berechenbaren Rückwärtswahrscheinlichkeiten
berechenbare_codes <- as.integer(
  colnames(matrix_rueckwaerts)[
    colSums(is.na(matrix_rueckwaerts)) == 0])

punkte_rekonstruktion <- punkte_rekonstruktion |>
  mutate(
    Prognose_moeglich =
      Kultur_2017 %in% berechenbare_codes)

# Anzahl Punkte nach Prognosemöglichkeit
table(punkte_rekonstruktion$Prognose_moeglich)

# 3. Top-3-Prognosen für 2016 berechnen ------------------
# 3.1 Unterschiedliche Kulturcodes von 2017 bestimmen
codes_2017 <- sort(unique(
  punkte_rekonstruktion$Kultur_2017))

length(codes_2017)

# 3.2 Top-3-Prognosen für jeden Kulturcode berechnen
prognosen_2016 <- bind_rows(
  lapply(codes_2017, function(code) {
    markov_prognose(
      code,
      matrix_rueckwaerts,
      top_n = 3) |>
      mutate(Kultur_2017 = code)}))

# Ergebnis kontrollieren
View(prognosen_2016)

# 3.3 Prognosen ins Wide-Format bringen
prognosen_2016_wide <- prognosen_2016 |>
  filter(!is.na(Rang)) |>
  select(
    Kultur_2017,
    Rang,
    Prognose_BLW,
    Wahrscheinlichkeit) |>
  pivot_wider(
    names_from = Rang,
    values_from = c(
      Prognose_BLW,
      Wahrscheinlichkeit))

View(prognosen_2016_wide)

# 4. Prognoseunsicherheit berechnen --------------------------------------------
unsicherheit_2016 <- bind_rows(
  lapply(codes_2017, function(code) {
    markov_unsicherheit(
      code,
      matrix_rueckwaerts) |>
      mutate(Kultur_2017 = code)}))

View(unsicherheit_2016)

# 5. Prognosen mit AS-Punkten verknüpfen -----------------
rekonstruktion_2016 <- punkte_rekonstruktion |>
  left_join(
    prognosen_2016_wide,
    by = "Kultur_2017") |>
  left_join(
    unsicherheit_2016,
    by = "Kultur_2017")

# Anzahl Punkte nach der Verknüpfung
nrow(rekonstruktion_2016)

# Anzahl eindeutiger AS-Punkte
n_distinct(rekonstruktion_2016$RELI)

# Anzahl möglicher und nicht möglicher Prognosen
table(is.na(rekonstruktion_2016$Prognose_BLW_1))

# Ausgewählte Attribute anzeigen
rekonstruktion_2016 |>
  st_drop_geometry() |>
  select(
    RELI,
    Kultur_2017,
    Prognose_BLW_1,
    Wahrscheinlichkeit_1,
    Prognose_BLW_2,
    Wahrscheinlichkeit_2,
    Prognose_BLW_3,
    Wahrscheinlichkeit_3,
    Entropie) |>
  head(15)

# 6. Häufigkeit der rekonstruierten Kulturen --------------
haeufigkeit_2016 <- rekonstruktion_2016 |>
  st_drop_geometry() |>
  count(Prognose_BLW_1, sort = TRUE) |>
  left_join(
    klassen |> select(blw_nr, blw_name),
    by = c("Prognose_BLW_1" = "blw_nr")) |>
  mutate(
    Anteil = round(n / sum(n) * 100, 2))

View(haeufigkeit_2016)

# Durchschnittliche Modellwahrscheinlichkeiten
rekonstruktion_2016 |>
  st_drop_geometry() |>
  summarise(
    Anzahl_Punkte = n(),
    Anzahl_Prognosen = sum(!is.na(Prognose_BLW_1)),
    Keine_Prognose = sum(is.na(Prognose_BLW_1)),
    Mittlere_Top1 = mean(Top1, na.rm = TRUE) * 100,
    Mittlere_Top3 = mean(Top3, na.rm = TRUE) * 100,
    Mittlere_Entropie = mean(Entropie, na.rm = TRUE))

# 7. Wahrscheinlichkeiten nach Nutzungsgruppen aggregieren ----
# 7.1 Kulturarten zu Nutzungsgruppen zusammenfassen
klassen_gruppen <- klassen |>
  mutate(
    Nutzungsgruppe = case_when(
      Erscheinung %in% c(
        "Acker",
        "Acker (Brache/Streifen)"
      ) ~ "Ackerland",
      Erscheinung == "Grasland (Kunstwiese)" ~ "Kunstwiese",
      Erscheinung %in% c(
        "Grasland",
        "Grasland (Streue)"
      ) ~ "Dauergrünland",
      TRUE ~ NA_character_)) |>
  select(blw_nr, Nutzungsgruppe)

# 7.2 Wahrscheinlichkeiten pro Nutzungsgruppe berechnen
prognosen_gruppen_2016 <- bind_rows(
  lapply(codes_2017, function(code) {
    markov_rueckwaerts(
      code,
      matrix_rueckwaerts) |>
      as_tibble() |>
      mutate(Kultur_2017 = code)})) |>
  left_join(
    klassen_gruppen,
    by = c("BLW_Code" = "blw_nr")) |>
  group_by(Kultur_2017, Nutzungsgruppe) |>
  summarise(
    Wahrscheinlichkeit = sum(Wahrscheinlichkeit),
    .groups = "drop")

View(prognosen_gruppen_2016)

# 7.3 Kontrolle der Wahrscheinlichkeitssummen
kontrolle_gruppen <- prognosen_gruppen_2016 |>
  group_by(Kultur_2017) |>
  summarise(
    Summe = sum(Wahrscheinlichkeit),
    .groups = "drop")

all(abs(kontrolle_gruppen$Summe - 1) < 1e-10)

# Kontrolle auf nicht zugeordnete Kulturarten
anyNA(prognosen_gruppen_2016$Nutzungsgruppe)

# 7.4 Wahrscheinlichste Nutzungsgruppe auswählen
prognose_gruppen_top1 <- prognosen_gruppen_2016 |>
  group_by(Kultur_2017) |>
  slice_max(
    Wahrscheinlichkeit,
    n = 1,
    with_ties = FALSE) |>
  ungroup() |>
  rename(
    Prognose_Gruppe_2016 = Nutzungsgruppe,
    Wahrscheinlichkeit_Gruppe = Wahrscheinlichkeit)

# 7.5 Gruppenwahrscheinlichkeiten ins Wide-Format bringen
gruppen_wide <- prognosen_gruppen_2016 |>
  pivot_wider(
    names_from = Nutzungsgruppe,
    values_from = Wahrscheinlichkeit,
    names_prefix = "P_2016_")

# 7.6 Nutzungsgruppen an die AS-Punkte anhängen
rekonstruktion_2016 <- rekonstruktion_2016 |>
  left_join(
    prognose_gruppen_top1,
    by = "Kultur_2017") |>
  left_join(
    gruppen_wide,
    by = "Kultur_2017")

# 7.7 Häufigkeit der rekonstruierten Nutzungsgruppen
haeufigkeit_gruppen_2016 <- rekonstruktion_2016 |>
  st_drop_geometry() |>
  group_by(Prognose_Gruppe_2016) |>
  summarise(
    Anzahl = n(),
    Mittlere_Wahrscheinlichkeit =
      mean(Wahrscheinlichkeit_Gruppe) * 100,
    .groups = "drop") |>
  mutate(
    Anteil = Anzahl / sum(Anzahl) * 100)

print(haeufigkeit_gruppen_2016)

# Anzahl Punkte kontrollieren
nrow(rekonstruktion_2016)

# 8. Visualisierung der Rekonstruktion ---------------------
# 8.1 Häufigkeit der rekonstruierten Kulturarten
plot_kulturarten_2016 <- haeufigkeit_2016 |>
  filter(!is.na(Prognose_BLW_1)) |>
  slice_max(n, n = 15, with_ties = FALSE) |>
  mutate(
    Kultur = paste0(Prognose_BLW_1, " – ", blw_name)) |>
  ggplot(aes(
    x = reorder(Kultur, n),
    y = n)) +
  geom_col(
    fill = "#238b45",
    width = 0.7) +
  geom_text(
    aes(label = n),
    hjust = -0.2,
    size = 3) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))) +
  coord_flip() +
  labs(
    title = "Rekonstruierte Kulturarten 2016",
    subtitle = "Die 15 häufigsten Top-1-Prognosen",
    x = NULL,
    y = "Anzahl AS-Punkte") +
  theme_minimal() +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank())

print(plot_kulturarten_2016)

# 8.2 Häufigkeit der rekonstruierten Nutzungsgruppen
# Einheitliche Farben für die Nutzungsgruppen
farben_gruppen <- c(
  "Ackerland" = "#D9B44A",
  "Kunstwiese" = "#91C875",
  "Dauergrünland" = "#238b45")
plot_nutzungsgruppen_2016 <- ggplot(
  haeufigkeit_gruppen_2016,
  aes(
    x = Prognose_Gruppe_2016,
    y = Anzahl,
    fill = Prognose_Gruppe_2016)) +
  geom_col(width = 0.65) +
  geom_text(
    aes(label = paste0(
      Anzahl, "\n",
      sprintf("%.1f %%", Anteil))),
    vjust = -0.4,
    size = 3.5) +
  scale_fill_manual(
    values = farben_gruppen) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))) +
  labs(
    title = "Rekonstruierte Nutzungsgruppen 2016",
    subtitle = "Probabilistische Rückwärtsextrapolation",
    x = NULL,
    y = "Anzahl AS-Punkte") +
  theme_minimal() +
  theme(
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank())

print(plot_nutzungsgruppen_2016)

# 8.3 Verteilung der Prognosewahrscheinlichkeiten
wahrscheinlichkeiten_2016 <- rekonstruktion_2016 |>
  st_drop_geometry() |>
  filter(!is.na(Top1)) |>
  mutate(
    Klasse = cut(
      Top1 * 100,
      breaks = seq(0, 100, 10),
      include.lowest = TRUE,
      labels = c(
        "0–10%", "10.1–20%", "20.1–30%",
        "30.1–40%", "40.1–50%", "50.1–60%",
        "60.1–70%", "70.1–80%", "80.1–90%",
        "90.1–100%"))) |>
  count(Klasse, .drop = FALSE) |>
  mutate(Anteil = n / sum(n) * 100)

plot_wahrscheinlichkeit_2016 <- ggplot(
  wahrscheinlichkeiten_2016,
  aes(x = Klasse, y = n, fill = Klasse)) +
  geom_col(width = 0.8) +
  geom_text(
    aes(label = n),
    vjust = -0.4,
    size = 3) +
  scale_fill_manual(
    values = c(
      "0–10%"   = "#d9f0d3",
      "10.1–20%"  = "#bde5b8",
      "20.1–30%"  = "#a1d99b",
      "30.1–40%"  = "#74c476",
      "40.1–50%"  = "#41ab5d",
      "50.1–60%"  = "#238b45",
      "60.1–70%"  = "#006d2c",
      "70.1–80%"  = "#005a24",
      "80.1–90%"  = "#00441b",
      "90.1–100%" = "#002d13")) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.1))) +
  labs(
    title = "Prognosewahrscheinlichkeiten der Rekonstruktion 2016",
    subtitle = "Wahrscheinlichkeit der Top-1-Kulturprognose",
    x = "Modellwahrscheinlichkeit",
    y = "Anzahl AS-Punkte") +
  theme_minimal() +
  theme(
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(
      angle = 45,
      hjust = 1))

print(plot_wahrscheinlichkeit_2016)

# 8.4 Kartografische Darstellung der Rekonstruktion --------
# 8.4.1 Kantons- und Gemeindegrenzen einlesen
pfad_grenzen <- here::here("data","swissBOUNDARIES3D_1_5_LV95_LN02.gpkg")

# Kantonsgrenze Zürich
kanton <- st_read(pfad_grenzen, query = "SELECT * FROM tlm_kantonsgebiet WHERE kantonsnummer = 1", quiet = TRUE)

# Gemeindegrenzen Zürich
gemeinden <- st_read(pfad_grenzen, query = "SELECT * FROM tlm_hoheitsgebiet WHERE kantonsnummer = 1", quiet = TRUE)

# Koordinatensystem an die AS-Punkte anpassen
kanton <- st_transform(kanton, st_crs(rekonstruktion_2016))

gemeinden <- st_transform(gemeinden, st_crs(rekonstruktion_2016))

# 8.4.2 Rekonstruierte Nutzungsgruppen kartieren
plot_karte_gruppen <- ggplot() +
  # Kantonsfläche als Hintergrund
  geom_sf(
    data = kanton,
    fill = "#f5f5f5",
    color = NA) +
  # Gemeindegrenzen
  geom_sf(
    data = gemeinden,
    fill = NA,
    color = "grey75",
    linewidth = 0.2) +
  # Rekonstruierte AS-Punkte
  geom_sf(
    data = rekonstruktion_2016,
    aes(color = Prognose_Gruppe_2016),
    size = 0.6) +
  # Kantonsgrenze
  geom_sf(
    data = kanton,
    fill = NA,
    color = "grey30",
    linewidth = 0.5) +
  scale_color_manual(
    values = farben_gruppen,
    name = "Nutzungsgruppe",
    na.value = "grey60") +
  labs(
    title = "Rekonstruierte landwirtschaftliche Nutzung 2016",
    subtitle = "Kanton Zürich – Markov-Modell erster Ordnung",
    caption = "Datengrundlage: Kulturflächen 2017–2025, swissBOUNDARIES3D") +
  theme_void() +
  theme(
    legend.position = "right",
    plot.title = element_text(size = 14),
    plot.subtitle = element_text(size = 11))

print(plot_karte_gruppen)

# 8.5 Prognoseunsicherheit kartieren ---------------------
# 8.5.1 Entropie in fünf Klassen einteilen
rekonstruktion_2016 <- rekonstruktion_2016 |>
  mutate(
    Entropie_Klasse = cut(
      Entropie,
      breaks = seq(0, 1, 0.2),
      include.lowest = TRUE,
      labels = c(
        "0.0–0.2",
        "0.2–0.4",
        "0.4–0.6",
        "0.6–0.8",
        "0.8–1.0")))

# Anzahl Punkte pro Entropieklasse
table(rekonstruktion_2016$Entropie_Klasse)

# 8.5.2 Karte der Prognoseunsicherheit
plot_karte_entropie <- ggplot() +
  geom_sf(
    data = kanton,
    fill = "#f5f5f5",
    color = NA) +
  geom_sf(
    data = gemeinden,
    fill = NA,
    color = "grey75",
    linewidth = 0.2) +
  geom_sf(
    data = rekonstruktion_2016,
    aes(color = Entropie_Klasse),
    size = 0.6,
    show.legend = TRUE) +
  geom_sf(
    data = kanton,
    fill = NA,
    color = "grey30",
    linewidth = 0.5) +
  scale_color_manual(
    values = c(
      "0.0–0.2" = "#ffffb2",
      "0.2–0.4" = "#fecc5c",
      "0.4–0.6" = "#fd8d3c",
      "0.6–0.8" = "#f03b20",
      "0.8–1.0" = "#bd0026"),
    drop = FALSE,
    na.value = "grey60",
    name = "Normalisierte\nEntropie") +
  labs(
    title = "Unsicherheit der Rekonstruktion 2016",
    subtitle = "Normalisierte Entropie der Kulturartenprognose",
    caption = "Datengrundlage: Kulturflächen 2017–2025, swissBOUNDARIES3D") +
  theme_void() +
  theme(
    legend.position = "right",
    plot.title = element_text(size = 14),
    plot.subtitle = element_text(size = 11))

print(plot_karte_entropie)

# 9. Ergebnisse speichern --------------------------------
pfad_ausgabe <- here::here("Analyse", "Rekonstruktion_2016")
dir.create(pfad_ausgabe, recursive = TRUE, showWarnings = FALSE)

# Rekonstruktion als GeoPackage speichern
st_write(
  rekonstruktion_2016,
  file.path(pfad_ausgabe, "Rekonstruktion_2016.gpkg"),
  layer = "Rekonstruktion_2016",
  delete_layer = TRUE,
  quiet = TRUE)

# Vollständige Attributtabelle ohne Geometrie
write.csv2(
  st_drop_geometry(rekonstruktion_2016),
  file.path(pfad_ausgabe, "Rekonstruktion_2016.csv"),
  row.names = FALSE)

# Häufigkeit der prognostizierten Kulturarten
write.csv2(
  haeufigkeit_2016,
  file.path(pfad_ausgabe, "Haeufigkeit_Kulturarten.csv"),
  row.names = FALSE)

# Häufigkeit der prognostizierten Nutzungsgruppen
write.csv2(
  haeufigkeit_gruppen_2016,
  file.path(pfad_ausgabe, "Haeufigkeit_Nutzungsgruppen.csv"),
  row.names = FALSE)

# Verteilung der Top-1-Wahrscheinlichkeiten
write.csv2(
  wahrscheinlichkeiten_2016,
  file.path(pfad_ausgabe, "Prognosewahrscheinlichkeiten.csv"),
  row.names = FALSE)

# Vollständige Rekonstruktion inklusive Geometrie
saveRDS(
  rekonstruktion_2016,
  file.path(pfad_ausgabe, "Rekonstruktion_2016.rds"))

# Top-3-Prognosen pro Kulturcode
saveRDS(
  prognosen_2016,
  file.path(pfad_ausgabe, "Top3_Prognosen.rds"))

# Wahrscheinlichkeiten der Nutzungsgruppen
saveRDS(
  prognosen_gruppen_2016,
  file.path(pfad_ausgabe, "Nutzungsgruppen_Wahrscheinlichkeiten.rds"))

# Visualisierunge speichern
pfad_visualisierung <- here::here("Visualisierungen", "Rekonstruktion_2016")
dir.create(pfad_visualisierung, recursive = TRUE, showWarnings = FALSE)

# Häufigkeit der Kulturarten
ggsave(
  file.path(pfad_visualisierung, "Kulturarten_2016.png"),
  plot = plot_kulturarten_2016,
  width = 25, height = 18,
  units = "cm", dpi = 300, bg = "white")

# Häufigkeit der Nutzungsgruppen
ggsave(
  file.path(pfad_visualisierung, "Nutzungsgruppen_2016.png"),
  plot = plot_nutzungsgruppen_2016,
  width = 20, height = 15,
  units = "cm", dpi = 300, bg = "white")

# Verteilung der Prognosewahrscheinlichkeiten
ggsave(
  file.path(pfad_visualisierung, "Prognosewahrscheinlichkeiten.png"),
  plot = plot_wahrscheinlichkeit_2016,
  width = 25, height = 15,
  units = "cm", dpi = 300, bg = "white")

# Karte der Nutzungsgruppen
ggsave(
  file.path(pfad_visualisierung, "Karte_Nutzungsgruppen_2016.png"),
  plot = plot_karte_gruppen,
  width = 25, height = 22,
  units = "cm", dpi = 300, bg = "white")

# Karte der Prognoseunsicherheit
ggsave(
  file.path(pfad_visualisierung, "Karte_Entropie_2016.png"),
  plot = plot_karte_entropie,
  width = 25, height = 22,
  units = "cm", dpi = 300, bg = "white")

# Gespeichertes GeoPackage erneut einlesen
kontrolle <- st_read(
  file.path(pfad_ausgabe, "Rekonstruktion_2016.gpkg"),
  quiet = TRUE)

# Anzahl Punkte kontrollieren
stopifnot(nrow(kontrolle) == nrow(rekonstruktion_2016))

# Eindeutigkeit der Punktnummern überprüfen
stopifnot(!anyDuplicated(kontrolle$RELI))

cat("Rekonstruktion 2016 erfolgreich gespeichert.")
