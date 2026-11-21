library(sf)
library(dplyr)
library(tidyr)
library(ggplot2)

# 1. Daten einlesen und Punkte filtern
pfad <- here::here(
  "data", "Arealstatistik_Kulturflaechen.gpkg")

daten <- st_read(pfad, quiet = TRUE) |>
  st_drop_geometry()

# Spaltennamen vereinheitlichen
# X2019_blw_nr wird zu 2019_blw_nr
names(daten) <- sub(
  "^X(?=20[0-9]{2}_)", "",
  names(daten),
  perl = TRUE)

# Untersuchungszeitraum
jahre <- 2019:2025

# BLW-Spalten definieren
blw_spalten <- paste0(jahre, "_blw_nr")

# Prüfen, ob alle benötigten Spalten vorhanden sind
stopifnot(
  "RELI" %in% names(daten),
  all(blw_spalten %in% names(daten))
)

# Anzahl Punkte vor Filterung
anzahl_vorher <- nrow(daten)

# Nur Punkte berücksichtigen, die mindestens
# in einem Jahr einen gültigen BLW-Eintrag besitzen
daten <- daten |>
  filter(
    if_any(
      all_of(blw_spalten),
      ~ !is.na(.x) &
        trimws(as.character(.x)) != ""
    )
  )

# Anzahl Punkte nach Filterung
cat("Punkte vorher:", anzahl_vorher, "\n")
cat("Punkte nachher:", nrow(daten), "\n")
cat("Ausgeschlossene Punkte:",
    anzahl_vorher - nrow(daten), "\n")

# 2. BLW-Daten ins Long-Format umwandeln
blw_lang <- daten |>
  select(RELI, all_of(blw_spalten)) |>
  pivot_longer(
    cols = all_of(blw_spalten),
    names_to = "jahr",
    values_to = "blw_nr") |>
  mutate(
    jahr = as.integer(sub("_blw_nr", "", jahr)),
    blw_nr = as.character(blw_nr),
    blw_nr = na_if(trimws(blw_nr), ""))

# 3. Kulturartenwechsel berechnen
wechsel_pro_punkt <- blw_lang |>
  arrange(RELI, jahr) |>
  group_by(RELI) |>
  mutate(
    # Kulturart des Vorjahres
    klasse_vorjahr = lag(blw_nr),
    
    # Ein Vergleich ist nur möglich, wenn
    # beide Jahre einen gültigen Eintrag besitzen
    vergleichbar = !is.na(blw_nr) &
      !is.na(klasse_vorjahr),
    
    # TRUE, wenn sich die Kulturart verändert hat
    wechsel = vergleichbar &
      blw_nr != klasse_vorjahr) |>
  summarise(
    # Anzahl gültiger Jahresvergleiche
    anzahl_vergleiche = sum(vergleichbar),
    
    # Anzahl festgestellter Kulturartenwechsel
    anzahl_wechsel = sum(wechsel, na.rm = TRUE),
    .groups = "drop")

# 4. Nur vollständige Zeitreihen berücksichtigen
# Bei 2019–2025 gibt es maximal 6 Jahresvergleiche.
# Damit alle Punkte vergleichbar sind, berücksichtigen wir für das Hauptdiagramm nur vollständige Zeitreihen.

wechsel_vollstaendig <- wechsel_pro_punkt |>
  filter(anzahl_vergleiche == 6)

# Kontrolle
cat(
  "Punkte insgesamt:",
  nrow(wechsel_pro_punkt), "\n")

cat(
  "Punkte mit vollständiger Zeitreihe:",
  nrow(wechsel_vollstaendig), "\n")

# 5. Häufigkeit der Wechsel bestimmen
haeufigkeit <- wechsel_vollstaendig |>
  count(
    anzahl_wechsel,
    name = "anzahl_punkte" ) |>
  complete(
    anzahl_wechsel = 0:6,
    fill = list(anzahl_punkte = 0) ) |>
  mutate(
    anteil = round(
      anzahl_punkte / sum(anzahl_punkte) * 100,
      1))

print(haeufigkeit)

# 6. Balkendiagramm erstellen
diagramm <- ggplot(
  haeufigkeit,
  aes(x = anzahl_wechsel, y = anzahl_punkte)) +
  geom_col(
    fill = "#D9B38C",
    width = 0.75) +
  geom_text(
    aes(label = anzahl_punkte),
    vjust = -0.4,
    size = 4) +
  scale_x_continuous(
    breaks = 0:6) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.1)),
    labels = scales::label_number(
      big.mark = "'")) +
  labs(
    title = "Häufigkeit der Kulturartenwechsel",
    subtitle = "Landwirtschaftliche Kulturflächen 2019–2025",
    x = "Anzahl Kulturartenwechsel pro RELI-Punkt",
    y = "Anzahl RELI-Punkte",
    caption = paste0(
      "Auswertung von ",
      nrow(wechsel_vollstaendig),
      " Punkten mit vollständiger Zeitreihe")) +
  theme_minimal() +
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold"))

print(diagramm)

# 7. Diagramm speichern
ggsave(
  filename = here::here(
    "Visualisierungen",
    "Haeufigkeit_Kulturartenwechsel.png"
  ),
  plot = diagramm,
  width = 22,
  height = 14,
  units = "cm",
  dpi = 300,
  bg = "white"
)
