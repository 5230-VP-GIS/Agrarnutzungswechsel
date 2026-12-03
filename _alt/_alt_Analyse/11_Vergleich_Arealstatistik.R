# 10_Vergleich_Arealstatistik.R
# Vergleich der rekonstruierten Nutzung 2016 mit der Arealstatistik
library(sf)
library(dplyr)
library(tidyr)
library(ggplot2)
library(readxl)
library(stringr)
library(here)

# 1. Daten einlesen -------------------------------------
# 1.1 Angereicherte Arealstatistik
punkte <- st_read(
  here::here("data", "Arealstatistik_Kulturflaechen.gpkg"),
  quiet = TRUE)

# 2.2 Rekonstruktion 2016
rekonstruktion_2016 <- readRDS(
  here::here(
    "Analyse",
    "Rekonstruktion_2016",
    "Rekonstruktion_2016.rds"))

# 1.3 Zuordnungstabelle der BLW-Kulturarten
klassen <- read.csv2(
  here::here(
    "Analyse",
    "Kulturflaechen_Nutzungskategorien_zugeordnet.csv"),
  fileEncoding = "UTF-8-BOM")
klassen$blw_nr <- as.integer(klassen$blw_nr)

# 1.4 Zuordnung der Arealstatistik zu den 17 CC-Klassen
zuordnung_as_cc <- read_excel(
  here::here(
    "Analyse",
    "nolu_nolc_cc_zurodnung.xlsx"),
  sheet = "CSV")

# 2. Eingelesene Daten kontrollieren ---------------------
# Anzahl Datensätze
nrow(punkte)
nrow(rekonstruktion_2016)
nrow(klassen)
nrow(zuordnung_as_cc)

# Spaltennamen der Zuordnungstabellen
names(klassen)
names(zuordnung_as_cc)

# Spaltennamen der Rekonstruktion
names(rekonstruktion_2016)

# Relevante Spalten der Arealstatistik suchen
names(punkte)[
  grepl(
    "NOLU|NOLC|JAHR|Jahr|jahr|FLUG|Flug|flug",
    names(punkte))]

# Alle Spaltennamen der Arealstatistik anzeigen
print(names(punkte))

# 3. Flugjahre der Arealstatistik kontrollieren ------------
# Verteilung der Flugjahre
punkte |>
  st_drop_geometry() |>
  count(FJ18, sort = TRUE)

# Flugjahre der rekonstruierten Punkte
rekonstruktion_2016 |>
  st_drop_geometry() |>
  count(FJ18, sort = TRUE)

# 4. BLW-Kulturarten der AS17-Klassifikation zuordnen ------
zuordnung_blw_as17 <- klassen |>
  mutate(
    AS17_Prognose = as.integer(
      str_extract(BFS_NOAS04_17, "^\\d+"))) |>
  select(
    blw_nr,
    AS17_Prognose)

# Rekonstruktion harmonisieren
vergleich_2016 <- rekonstruktion_2016 |>
  left_join(
    zuordnung_blw_as17,
    by = c("Prognose_BLW_1" = "blw_nr"))

# Verteilung der prognostizierten AS17-Klassen
vergleich_2016 |>
  st_drop_geometry() |>
  count(AS17_Prognose, sort = TRUE)

# Punkte ohne eindeutige Zuordnung
sum(is.na(vergleich_2016$AS17_Prognose))

# 5. Harmonisierung und Vergleichsdatensätze erstellen ----
# 5.1 Vergleich 2016: Rekonstruktion vs. Arealstatistik
vergleich_2016 <- rekonstruktion_2016 |>
  filter(FJ18 == 2016) |>
  left_join(
    zuordnung_blw_as17 |>
      rename(AS17_Rekonstruktion = AS17_Prognose),
    by = c("Prognose_BLW_1" = "blw_nr")) |>
  mutate(
    AS17_Tatsaechlich = as.integer(AS18_17),
    Uebereinstimmung =
      AS17_Rekonstruktion == AS17_Tatsaechlich)

# 5.2 Vergleich 2017: BLW-Kulturflächen vs. Arealstatistik
vergleich_2017 <- rekonstruktion_2016 |>
  filter(FJ18 == 2017) |>
  left_join(
    zuordnung_blw_as17 |>
      rename(AS17_BLW = AS17_Prognose),
    by = c("Kultur_2017" = "blw_nr")) |>
  mutate(
    AS17_Tatsaechlich = as.integer(AS18_17),
    Uebereinstimmung =
      AS17_BLW == AS17_Tatsaechlich)

# 6. Harmonisierung kontrollieren ------------------------
# Anzahl Punkte
nrow(vergleich_2016)
nrow(vergleich_2017)

# Vergleich 2016
vergleich_2016 |>
  st_drop_geometry() |>
  count(
    AS17_Rekonstruktion,
    AS17_Tatsaechlich,
    sort = TRUE) |>
  head(15)

# Vergleich 2017
vergleich_2017 |>
  st_drop_geometry() |>
  count(
    AS17_BLW,
    AS17_Tatsaechlich,
    sort = TRUE) |>
  head(15)

# Nicht vergleichbare Punkte
sum(is.na(vergleich_2016$Uebereinstimmung))
sum(is.na(vergleich_2017$Uebereinstimmung))

# 7. Übereinstimmungsquoten berechnen ----------------------
berechne_uebereinstimmung <- function(daten) {
  daten |>
    st_drop_geometry() |>
    summarise(
      Anzahl_Punkte = n(),
      Vergleichbar = sum(!is.na(Uebereinstimmung)),
      Nicht_vergleichbar = sum(is.na(Uebereinstimmung)),
      Uebereinstimmend = sum(Uebereinstimmung, na.rm = TRUE),
      Abweichend = sum(!Uebereinstimmung, na.rm = TRUE),
      Uebereinstimmung_Prozent =
        mean(Uebereinstimmung, na.rm = TRUE) * 100,
      Abweichung_Prozent =
        mean(!Uebereinstimmung, na.rm = TRUE) * 100)}

# Vergleich 2016
ergebnis_2016 <- berechne_uebereinstimmung(vergleich_2016)

# Vergleich 2017
ergebnis_2017 <- berechne_uebereinstimmung(vergleich_2017)

print(ergebnis_2016)
print(ergebnis_2017)

# 8. Konfusionsmatrizen erstellen -------------------------
# Vergleich 2016
konfusion_2016 <- vergleich_2016 |>
  st_drop_geometry() |>
  filter(!is.na(Uebereinstimmung)) |>
  count(
    AS17_Rekonstruktion,
    AS17_Tatsaechlich,
    name = "Anzahl")

# Vergleich 2017
konfusion_2017 <- vergleich_2017 |>
  st_drop_geometry() |>
  filter(!is.na(Uebereinstimmung)) |>
  count(
    AS17_BLW,
    AS17_Tatsaechlich,
    name = "Anzahl")

View(konfusion_2016)
View(konfusion_2017)

# 8.2 Häufigste Abweichungen ------------------------------
# Abweichungen 2016
abweichungen_2016 <- konfusion_2016 |>
  filter(AS17_Rekonstruktion != AS17_Tatsaechlich) |>
  arrange(desc(Anzahl))

# Abweichungen 2017
abweichungen_2017 <- konfusion_2017 |>
  filter(AS17_BLW != AS17_Tatsaechlich) |>
  arrange(desc(Anzahl))

# Die zehn häufigsten Abweichungen anzeigen
head(abweichungen_2016, 10)
head(abweichungen_2017, 10)

# 9. Relative Konfusionsmatrizen -------------------------
# Alle 17 AS-Klassen definieren
alle_klassen <- 1:17

# Gemeinsame Prozentklassen
prozent_klassen <- c(
  "0–10%", "10.1–20%", "20.1–30%", "30.1–40%", "40.1–50%",
  "50.1–60%", "60.1–70%", "70.1–80%", "80.1–90%", "90.1–100%")

# Funktion zur Vervollständigung der Konfusionsmatrix
berechne_konfusion_rel <- function(daten, blw_spalte) {
  daten |>
    rename(BLW_Klasse = {{ blw_spalte }}) |>
    complete(
      BLW_Klasse = alle_klassen,
      AS17_Tatsaechlich = alle_klassen,
      fill = list(Anzahl = 0)) |>
    group_by(BLW_Klasse) |>
    mutate(
      Anteil = if (sum(Anzahl) > 0) {
        Anzahl / sum(Anzahl) * 100
      } else {
        rep(0, n())},
      
      Klasse = cut(
        Anteil,
        breaks = seq(0, 100, 10),
        include.lowest = TRUE,
        labels = prozent_klassen)) |>
    ungroup() |>
    mutate(
      BLW_Klasse = factor(BLW_Klasse, levels = alle_klassen),
      AS17_Tatsaechlich = factor(
        AS17_Tatsaechlich,
        levels = alle_klassen),
      Klasse = factor(Klasse, levels = prozent_klassen))}

# Konfusionsmatrix 2016
konfusion_2016_rel <- berechne_konfusion_rel(
  konfusion_2016,
  AS17_Rekonstruktion)

# Konfusionsmatrix 2017
konfusion_2017_rel <- berechne_konfusion_rel(
  konfusion_2017,
  AS17_BLW)

# Kontrolle: jeweils 289 Kombinationen
nrow(konfusion_2016_rel)
nrow(konfusion_2017_rel)

# 9.2 Diskrete Farbskala definieren ----------------------
farben_skala <- c(
  "0–10%"   = "#edf8e9",
  "10.1–20%"  = "#d9f0d3",
  "20.1–30%"  = "#bde5b8",
  "30.1–40%"  = "#a1d99b",
  "40.1–50%"  = "#74c476",
  "50.1–60%"  = "#41ab5d",
  "60.1–70%"  = "#238b45",
  "70.1–80%"  = "#006d2c",
  "80.1–90%"  = "#005a24",
  "90.1–100%" = "#00441b")

# 9.3 Plotfunktion für Konfusionsmatrizen ----------------
plot_konfusion <- function(daten, titel, y_achse) {
  ggplot(
    daten,
    aes(
      x = AS17_Tatsaechlich,
      y = BLW_Klasse,
      fill = Klasse)) +
    geom_tile(
      color = "white",
      linewidth = 0.3,
      show.legend = TRUE) +
    geom_text(
      aes(
        label = ifelse(
          Anteil >= 0,
          sprintf("%.1f", Anteil),
          "")), size = 2.5) +
    scale_fill_manual(
      values = farben_skala,
      limits = prozent_klassen,
      breaks = prozent_klassen,
      drop = FALSE,
      name = "Anteil [%]") +
    scale_x_discrete(drop = FALSE) +
    scale_y_discrete(drop = FALSE) +
    coord_equal() +
    labs(
      title = titel,
      x = "Arealstatistik (AS17)",
      y = y_achse) +
    theme_minimal() +
    theme(
      panel.grid = element_blank(),
      axis.text.x = element_text(size = 8),
      axis.text.y = element_text(size = 8))}

# 9.4 Konfusionsmatrizen darstellen ---------------------
# Vergleich 2016
plot_konfusion_2016 <- plot_konfusion(
  konfusion_2016_rel,
  "Vergleich Rekonstruktion und Arealstatistik 2016",
  "Rekonstruktion 2016 (AS17)")

# Vergleich 2017
plot_konfusion_2017 <- plot_konfusion(
  konfusion_2017_rel,
  "Vergleich BLW-Kulturflächen und Arealstatistik 2017",
  "BLW-Kulturflächen 2017 (AS17)")

# Diagramme anzeigen
print(plot_konfusion_2016)
print(plot_konfusion_2017)

# 10. Übereinstimmung pro AS17-Klasse ----------------------
# Gemeinsame Funktion für beide Vergleiche
berechne_genauigkeit_klasse <- function(daten, klassenspalte) {
  daten |>
    st_drop_geometry() |>
    filter(!is.na(Uebereinstimmung)) |>
    group_by(Klasse = {{ klassenspalte }}) |>
    summarise(
      Anzahl = n(),
      Uebereinstimmend = sum(Uebereinstimmung),
      Abweichend = sum(!Uebereinstimmung),
      Uebereinstimmung_Prozent =
        mean(Uebereinstimmung) * 100,
      Abweichung_Prozent =
        mean(!Uebereinstimmung) * 100,
      .groups = "drop") |>
    arrange(Klasse)}

# Vergleich 2016
genauigkeit_klasse_2016 <- berechne_genauigkeit_klasse(
  vergleich_2016,
  AS17_Rekonstruktion)

# Vergleich 2017
genauigkeit_klasse_2017 <- berechne_genauigkeit_klasse(
  vergleich_2017,
  AS17_BLW)

# Ergebnisse anzeigen
print(genauigkeit_klasse_2016)
print(genauigkeit_klasse_2017)

# 10.2 Ergebnisse zusammenführen -------------------------
genauigkeit_klassen <- bind_rows(
  genauigkeit_klasse_2016 |>
    mutate(Vergleich = "2016 – Rekonstruktion"),
  genauigkeit_klasse_2017 |>
    mutate(Vergleich = "2017 – BLW")) |>
  mutate(
    Klasse = factor(Klasse, levels = 1:17))

print(genauigkeit_klassen)

# 10.3 Übereinstimmung nach AS17-Klasse -------------------
plot_genauigkeit_klassen <- ggplot(
  genauigkeit_klassen,
  aes(
    x = Klasse,
    y = Uebereinstimmung_Prozent,
    fill = Vergleich)) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7) +
  geom_text(
    aes(
      label = sprintf("%.1f %%", Uebereinstimmung_Prozent)),
    position = position_dodge(width = 0.8),
    hjust = -0.15,
    size = 3) +
  coord_flip() +
  scale_x_discrete(drop = FALSE) +
  scale_y_continuous(
    limits = c(0, 110),
    breaks = seq(0, 100, 20),
    labels = function(x) paste0(x, "%")) +
  scale_fill_manual(
    values = c(
      "2016 – Rekonstruktion" = "#238b45",
      "2017 – BLW" = "#a1d99b")) +
  labs(
    title = "Übereinstimmung nach AS17-Klasse",
    subtitle = "Vergleich der Rekonstruktion 2016 und der BLW-Kulturflächen 2017 mit der Arealstatistik",
    x = "AS17-Klasse der BLW-Daten bzw. Rekonstruktion",
    y = "Übereinstimmung",
    fill = "Vergleich") +
  theme_minimal() +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "bottom")

print(plot_genauigkeit_klassen)

# 10.4 Absolute Abweichungen pro Klasse ------------------
plot_abweichungen_klassen <- ggplot(
  genauigkeit_klassen,
  aes(
    x = Klasse,
    y = Abweichend,
    fill = Vergleich)) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7) +
  coord_flip() +
  scale_x_discrete(drop = FALSE) +
  scale_fill_manual(
    values = c(
      "2016 – Rekonstruktion" = "#238b45",
      "2017 – BLW" = "#a1d99b")) +
  labs(
    title = "Abweichungen nach AS17-Klasse",
    subtitle = "Absolute Anzahl nicht übereinstimmender AS-Punkte",
    x = "AS17-Klasse der BLW-Daten bzw. Rekonstruktion",
    y = "Anzahl abweichender Punkte",
    fill = "Vergleich") +
  theme_minimal() +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "bottom")

print(plot_abweichungen_klassen)

# 11. Räumliche Darstellung der Abweichungen -------------
# Funktion zur Klassifikation der Vergleichsergebnisse
klassifiziere_vergleich <- function(daten) {
  daten |>
    mutate(
      Vergleichsergebnis = case_when(
        is.na(Uebereinstimmung) ~ "Nicht vergleichbar",
        Uebereinstimmung ~ "Übereinstimmung",
        TRUE ~ "Abweichung"
      ),
      Vergleichsergebnis = factor(
        Vergleichsergebnis,
        levels = c(
          "Übereinstimmung",
          "Abweichung",
          "Nicht vergleichbar")))}

vergleich_2016 <- klassifiziere_vergleich(vergleich_2016)
vergleich_2017 <- klassifiziere_vergleich(vergleich_2017)

# Häufigkeiten kontrollieren
table(vergleich_2016$Vergleichsergebnis)
table(vergleich_2017$Vergleichsergebnis)

# Einheitliche Farben
farben_vergleich <- c(
  "Übereinstimmung" = "#238b45",
  "Abweichung" = "#d73027",
  "Nicht vergleichbar" = "#999999")

# Kartenfunktion
plot_vergleich_karte <- function(daten, titel, untertitel) {
  ggplot() +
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
      data = daten,
      aes(color = Vergleichsergebnis),
      size = 0.8,
      alpha = 0.85) +
    geom_sf(
      data = kanton,
      fill = NA,
      color = "grey30",
      linewidth = 0.5) +
    scale_color_manual(
      values = farben_vergleich,
      drop = FALSE,
      name = "Vergleichsergebnis") +
    labs(
      title = titel,
      subtitle = untertitel,
      caption = "Datengrundlage: BLW-Kulturflächen, Arealstatistik") +
    theme_void() +
    theme(
      legend.position = "right")}

plot_karte_vergleich_2016 <- plot_vergleich_karte(
  vergleich_2016,
  "Übereinstimmung zwischen Rekonstruktion und Arealstatistik 2016",
  "Kanton Zürich – 5'502 AS-Punkte")

print(plot_karte_vergleich_2016)

plot_karte_vergleich_2017 <- plot_vergleich_karte(
  vergleich_2017,
  "Übereinstimmung zwischen BLW-Kulturflächen und Arealstatistik 2017",
  "Kanton Zürich – 2'160 AS-Punkte")

print(plot_karte_vergleich_2017)

# 12. Modellunsicherheit und AS-Übereinstimmung -----------
# 12.1 Übereinstimmung nach Top-1-Wahrscheinlichkeit
vergleich_wahrscheinlichkeit <- vergleich_2016 |>
  st_drop_geometry() |>
  filter(
    !is.na(Uebereinstimmung),
    !is.na(Top1)) |>
  mutate(
    Wahrscheinlichkeitsklasse = cut(
      Top1 * 100,
      breaks = seq(0, 100, 10),
      include.lowest = TRUE,
      labels = c(
        "0–10%", "10.1–20%", "20.1–30%",
        "30.1–40%", "40.1–50%", "50.1–60%",
        "60.1–70%", "70.1–80%", "80.1–90%",
        "90.1–100%"))) |>
  group_by(Wahrscheinlichkeitsklasse) |>
  summarise(
    Anzahl = n(),
    Uebereinstimmend = sum(Uebereinstimmung),
    Abweichend = sum(!Uebereinstimmung),
    Uebereinstimmung_Prozent =
      mean(Uebereinstimmung) * 100,
    Mittlere_Wahrscheinlichkeit =
      mean(Top1) * 100,
    .groups = "drop")

print(vergleich_wahrscheinlichkeit)

# 12.2 Diagramm der Übereinstimmung nach Wahrscheinlichkeit
plot_vergleich_wahrscheinlichkeit <- ggplot(
  vergleich_wahrscheinlichkeit,
  aes(
    x = Wahrscheinlichkeitsklasse,
    y = Uebereinstimmung_Prozent)) +
  geom_col(
    fill = "#238b45",
    width = 0.7) +
  geom_text(
    aes(
      label = paste0(
        sprintf("%.1f %%", Uebereinstimmung_Prozent),
        "\n(n = ", Anzahl, ")")),
    vjust = -0.4,
    size = 3) +
  scale_y_continuous(
    limits = c(0, 115),
    breaks = seq(0, 100, 20)) +
  labs(
    title = "AS-Übereinstimmung nach Prognosewahrscheinlichkeit",
    subtitle = "Rekonstruktion 2016 – Kanton Zürich",
    x = "Top-1-Modellwahrscheinlichkeit",
    y = "Übereinstimmung mit der Arealstatistik [%]") +
  theme_minimal() +
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(
      angle = 45,
      hjust = 1))

print(plot_vergleich_wahrscheinlichkeit)

# 12.3 Übereinstimmung nach Entropie ----------------------
vergleich_entropie <- vergleich_2016 |>
  st_drop_geometry() |>
  filter(
    !is.na(Uebereinstimmung),
    !is.na(Entropie)) |>
  mutate(
    Entropieklasse = cut(
      Entropie,
      breaks = seq(0, 1, 0.2),
      include.lowest = TRUE,
      labels = c(
        "0.0–0.2",
        "0.2–0.4",
        "0.4–0.6",
        "0.6–0.8",
        "0.8–1.0"))) |>
  group_by(Entropieklasse) |>
  summarise(
    Anzahl = n(),
    Uebereinstimmend = sum(Uebereinstimmung),
    Abweichend = sum(!Uebereinstimmung),
    Uebereinstimmung_Prozent =
      mean(Uebereinstimmung) * 100,
    Mittlere_Entropie = mean(Entropie),
    .groups = "drop")

print(vergleich_entropie)

# 12.4 Diagramm der Übereinstimmung nach Entropie
farben_entropie <- c(
  "0.0–0.2" = "#ffffb2",
  "0.2–0.4" = "#fecc5c",
  "0.4–0.6" = "#fd8d3c",
  "0.6–0.8" = "#f03b20",
  "0.8–1.0" = "#bd0026")

plot_vergleich_entropie <- ggplot(
  vergleich_entropie,
  aes(
    x = Entropieklasse,
    y = Uebereinstimmung_Prozent,
    fill = Entropieklasse)) +
  geom_col(width = 0.7) +
  geom_text(
    aes(
      label = paste0(
        sprintf("%.1f %%", Uebereinstimmung_Prozent),
        "\n(n = ", Anzahl, ")")),
    vjust = -0.4,
    size = 3) +
  scale_fill_manual(
    values = farben_entropie,
    drop = FALSE) +
  scale_y_continuous(
    limits = c(0, 115),
    breaks = seq(0, 100, 20)) +
  labs(
    title = "AS-Übereinstimmung nach Prognoseunsicherheit",
    subtitle = "Rekonstruktion 2016 – Kanton Zürich",
    x = "Normalisierte Entropie",
    y = "Übereinstimmung mit der Arealstatistik [%]") +
  theme_minimal() +
  theme(
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank())

print(plot_vergleich_entropie)

# 12.5 Zusammensetzung nach Wahrscheinlichkeitsklasse ----
vergleich_klassen_wahrscheinlichkeit <- vergleich_2016 |>
  st_drop_geometry() |>
  filter(
    !is.na(Uebereinstimmung),
    !is.na(Top1)) |>
  mutate(
    Wahrscheinlichkeitsklasse = cut(
      Top1 * 100,
      breaks = seq(0, 100, 10),
      include.lowest = TRUE)) |>
  group_by(
    Wahrscheinlichkeitsklasse,
    AS17_Rekonstruktion) |>
  summarise(
    Anzahl = n(),
    Uebereinstimmung_Prozent =
      mean(Uebereinstimmung) * 100,
    .groups = "drop") |>
  arrange(
    Wahrscheinlichkeitsklasse,
    desc(Anzahl))

print(vergleich_klassen_wahrscheinlichkeit, n = Inf)

# 13. Aggregation der Wahrscheinlichkeiten auf AS17 --------
# 13.1 Vollständige Rückwärtsmatrix einlesen
matrix_rueckwaerts <- readRDS(here::here("Analyse","Uebergangsmatrizen","Matrix_rueckwaerts.rds"))

# Markov-Funktionen einlesen
source(here::here("Analyse", "08_Markov_Funktionen.R"))

# 13.2 Vollständige Wahrscheinlichkeitsverteilungen
codes_2017 <- sort(unique(vergleich_2016$Kultur_2017))
wahrscheinlichkeiten_blw <- bind_rows(
  lapply(codes_2017, function(code) {
    ergebnis <- markov_rueckwaerts(
      code,
      matrix_rueckwaerts)
    
    if (is.null(ergebnis)) return(NULL)
    ergebnis |>
      mutate(Kultur_2017 = code)}))

# Anzahl unterschiedlicher Ausgangskulturen
n_distinct(wahrscheinlichkeiten_blw$Kultur_2017)

# 13.3 BLW-Codes den AS17-Klassen zuordnen
wahrscheinlichkeiten_as17 <- wahrscheinlichkeiten_blw |>
  left_join(
    zuordnung_blw_as17,
    by = c("BLW_Code" = "blw_nr")) |>
  rename(
    AS17_Klasse = AS17_Prognose)

# Nicht zugeordnete Wahrscheinlichkeitsmasse prüfen
kontrolle_zuordnung <- wahrscheinlichkeiten_as17 |>
  group_by(Kultur_2017) |>
  summarise(
    Wahrscheinlichkeit_gesamt = sum(Wahrscheinlichkeit),
    
    Wahrscheinlichkeit_ohne_AS17 = sum(
      Wahrscheinlichkeit[is.na(AS17_Klasse)]),
    .groups = "drop")

summary(kontrolle_zuordnung$Wahrscheinlichkeit_ohne_AS17)

max(kontrolle_zuordnung$Wahrscheinlichkeit_ohne_AS17)

# 13.4 Wahrscheinlichkeiten nach AS17-Klassen aggregieren
prognosen_as17 <- wahrscheinlichkeiten_as17 |>
  filter(!is.na(AS17_Klasse)) |>
  group_by(Kultur_2017, AS17_Klasse) |>
  summarise(
    Wahrscheinlichkeit_AS17 = sum(Wahrscheinlichkeit),
    .groups = "drop")

View(prognosen_as17)

# 13.5 Wahrscheinlichste AS17-Klasse bestimmen
prognose_as17_top1 <- prognosen_as17 |>
  group_by(Kultur_2017) |>
  slice_max(
    Wahrscheinlichkeit_AS17,
    n = 1,
    with_ties = FALSE) |>
  ungroup() |>
  rename(
    AS17_Aggregiert = AS17_Klasse,
    P_AS17_Aggregiert = Wahrscheinlichkeit_AS17)

# 13.6 Aggregierte Prognosen an AS-Punkte anhängen
vergleich_2016 <- vergleich_2016 |>
  left_join(
    prognose_as17_top1,
    by = "Kultur_2017") |>
  mutate(
    Uebereinstimmung_Aggregiert =
      AS17_Aggregiert == AS17_Tatsaechlich)

# Anzahl Punkte kontrollieren
nrow(vergleich_2016)

# 14. Vergleich der beiden AS17-Prognosemethoden -----------
vergleich_methoden <- vergleich_2016 |>
  st_drop_geometry() |>
  filter(
    !is.na(Uebereinstimmung),
    !is.na(Uebereinstimmung_Aggregiert))

ergebnis_methoden <- vergleich_methoden |>
  summarise(
    Anzahl = n(),
    Uebereinstimmung_Top1 =
      mean(Uebereinstimmung) * 100,
    Uebereinstimmung_Aggregiert =
      mean(Uebereinstimmung_Aggregiert) * 100,
    Veraenderung_Prozentpunkte =
      Uebereinstimmung_Aggregiert -
      Uebereinstimmung_Top1)

print(ergebnis_methoden)

# 14.2 Unterschiede zwischen den Prognosemethoden
unterschiede_methoden <- vergleich_methoden |>
  summarise(
    Anzahl = n(),
    Gleiche_AS17_Prognose =
      sum(AS17_Rekonstruktion == AS17_Aggregiert),
    Unterschiedliche_AS17_Prognose =
      sum(AS17_Rekonstruktion != AS17_Aggregiert),
    Anteil_Unterschiedlich =
      mean(AS17_Rekonstruktion != AS17_Aggregiert) * 100,
    Nur_Top1_richtig = sum(
      Uebereinstimmung & !Uebereinstimmung_Aggregiert),
    Nur_Aggregation_richtig = sum(
      !Uebereinstimmung & Uebereinstimmung_Aggregiert))

print(unterschiede_methoden)

# 14.3 Fehlende AS17-Zuordnungen untersuchen --------------
# Kulturcodes mit hoher nicht zugeordneter Wahrscheinlichkeit
kontrolle_zuordnung |>
  arrange(desc(Wahrscheinlichkeit_ohne_AS17)) |>
  head(15)

# Anzahl betroffener AS-Punkte
vergleich_2016 |>
  st_drop_geometry() |>
  left_join(
    kontrolle_zuordnung |>
      select(
        Kultur_2017,
        Wahrscheinlichkeit_ohne_AS17),
    by = "Kultur_2017") |>
  mutate(
    Anteil_nicht_zugeordnet =
      Wahrscheinlichkeit_ohne_AS17 * 100) |>
  summarise(
    Anzahl = n(),
    Punkte_ueber_10_Prozent =
      sum(Anteil_nicht_zugeordnet > 10, na.rm = TRUE),
    Punkte_ueber_50_Prozent =
      sum(Anteil_nicht_zugeordnet > 50, na.rm = TRUE),
    Mittlerer_Anteil =
      mean(Anteil_nicht_zugeordnet, na.rm = TRUE))

# 14.4 Betroffene Punkte überprüfen -----------------------
kontrolle_punkte <- vergleich_2016 |>
  st_drop_geometry() |>
  left_join(
    kontrolle_zuordnung |>
      select(Kultur_2017, Wahrscheinlichkeit_ohne_AS17),
    by = "Kultur_2017") |>
  mutate(
    Hoher_Fehlanteil = Wahrscheinlichkeit_ohne_AS17 > 0.5,
    Keine_AS17_Zuordnung = is.na(AS17_Rekonstruktion))

# Kreuztabelle erstellen
table(
  kontrolle_punkte$Hoher_Fehlanteil,
  kontrolle_punkte$Keine_AS17_Zuordnung)

# Betroffene Ausgangskulturen anzeigen
kontrolle_punkte |>
  filter(Hoher_Fehlanteil) |>
  count(Kultur_2017, sort = TRUE)

# 15. Ergebnisse speichern -------------------------------
pfad_ausgabe <- here::here("Analyse", "Vergleich_Arealstatistik")

dir.create(pfad_ausgabe, recursive = TRUE, showWarnings = FALSE)

# Vergleich 2016
st_write(vergleich_2016, file.path(pfad_ausgabe, "Vergleich_2016.gpkg"), delete_dsn = TRUE, quiet = TRUE)

# Vergleich 2017
st_write(vergleich_2017, file.path(pfad_ausgabe, "Vergleich_2017.gpkg"), delete_dsn = TRUE, quiet = TRUE)

# Zusammenfassende Ergebnisse
write.csv2(ergebnis_2016, file.path(pfad_ausgabe, "Uebereinstimmung_2016.csv"), row.names = FALSE)

write.csv2(ergebnis_2017, file.path(pfad_ausgabe, "Uebereinstimmung_2017.csv"), row.names = FALSE)

# Relative Konfusionsmatrizen
write.csv2(konfusion_2016_rel,file.path(pfad_ausgabe, "Konfusionsmatrix_2016.csv"),row.names = FALSE)

write.csv2(konfusion_2017_rel, file.path(pfad_ausgabe, "Konfusionsmatrix_2017.csv"), row.names = FALSE)

# Vollständige Vergleichsobjekte für spätere Analysen
saveRDS(vergleich_2016, file.path(pfad_ausgabe, "Vergleich_2016.rds"))

saveRDS(vergleich_2017, file.path(pfad_ausgabe, "Vergleich_2017.rds"))

# 16. Visualisierungen speichern -------------------------
pfad_visualisierung <- here::here("Visualisierungen", "Vergleich_Arealstatistik")
dir.create(pfad_visualisierung, recursive = TRUE, showWarnings = FALSE)

# 16.2 Diagramme speichern ------------------------------
# Konfusionsmatrix 2016
ggsave(
  file.path(pfad_visualisierung, "Konfusionsmatrix_2016.png"),
  plot = plot_konfusion_2016,
  width = 24, height = 20,
  units = "cm", dpi = 300, bg = "white")

# Konfusionsmatrix 2017
ggsave(
  file.path(pfad_visualisierung, "Konfusionsmatrix_2017.png"),
  plot = plot_konfusion_2017,
  width = 24, height = 20,
  units = "cm", dpi = 300, bg = "white")

# Übereinstimmung nach AS17-Klasse
ggsave(
  file.path(pfad_visualisierung, "Uebereinstimmung_Klassen.png"),
  plot = plot_genauigkeit_klassen,
  width = 25, height = 18,
  units = "cm", dpi = 300, bg = "white")

# Absolute Abweichungen nach AS17-Klasse
ggsave(
  file.path(pfad_visualisierung, "Abweichungen_Klassen.png"),
  plot = plot_abweichungen_klassen,
  width = 25, height = 18,
  units = "cm", dpi = 300, bg = "white")

# AS-Übereinstimmung nach Top-1-Wahrscheinlichkeit
ggsave(
  file.path(pfad_visualisierung, "Uebereinstimmung_Wahrscheinlichkeit.png"),
  plot = plot_vergleich_wahrscheinlichkeit,
  width = 24, height = 17,
  units = "cm", dpi = 300, bg = "white")

# AS-Übereinstimmung nach Entropie
ggsave(
  file.path(pfad_visualisierung, "Uebereinstimmung_Entropie.png"),
  plot = plot_vergleich_entropie,
  width = 22, height = 16,
  units = "cm", dpi = 300, bg = "white")

# 16.3 Karten speichern ---------------------------------

# Räumliche Übereinstimmung 2016
ggsave(
  file.path(pfad_visualisierung, "Karte_Vergleich_2016.png"),
  plot = plot_karte_vergleich_2016,
  width = 25, height = 22,
  units = "cm", dpi = 300, bg = "white")

# Räumliche Übereinstimmung 2017
ggsave(
  file.path(pfad_visualisierung, "Karte_Vergleich_2017.png"),
  plot = plot_karte_vergleich_2017,
  width = 25, height = 22,
  units = "cm", dpi = 300, bg = "white")
