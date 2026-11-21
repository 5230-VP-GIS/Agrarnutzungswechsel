# Der Expected Calibration Error (ECE) beschreibt die gewichtete
# mittlere absolute Abweichung zwischen der prognostizierten
# Wahrscheinlichkeit und der tatsächlich erreichten Trefferquote
# innerhalb der jeweiligen Wahrscheinlichkeitsklassen.
#
# Für die Modellvalidierung Zürich 2021 beträgt der ECE
# 0.467 Prozentpunkte. Das Modell ist damit insgesamt gut kalibriert.
#
# Die Ergebnisse können jedoch nicht unmittelbar auf andere
# Untersuchungsjahre oder Untersuchungsgebiete übertragen werden.

library(dplyr)
library(tidyr)
library(ggplot2)
library(here)

# 1. Daten einlesen ------------------------------------------------------------
pfad_matrizen <- here::here(
  "Analyse", "Uebergangsmatrizen")

# Sämtliche gefilterten Jahresübergänge einlesen
uebergaenge <- readRDS(
  file.path(pfad_matrizen, "Kulturuebergaenge.rds"))

# Markov-Funktionen einlesen
source(here::here("Analyse", "07_Markov_Funktionen.R"))

# Validierungsjahr festlegen
validierungsjahr <- 2021

# 3. Trainings- und Validierungsdaten ------------------------------------------
# Alle Übergänge ohne Beteiligung des Validierungsjahres
trainingsdaten <- uebergaenge |>
  filter(
    Jahr != validierungsjahr,
    Jahr_nachher != validierungsjahr)

# Übergang 2021 zu 2022 für die Validierung
validierungsdaten <- uebergaenge |>
  filter(
    Jahr == validierungsjahr,
    Jahr_nachher == validierungsjahr + 1)

# Anzahl Beobachtungen kontrollieren
nrow(trainingsdaten)
nrow(validierungsdaten)

# Verwendete Trainingsperioden kontrollieren
trainingsdaten |>
  count(Jahr, Jahr_nachher)

# 4. Rückwärtsmatrix aus Trainingsdaten berechnen --------
# Kulturcodes der Trainingsdaten bestimmen
kulturcodes_training <- sort(unique(c(
  trainingsdaten$Kultur_vorher,
  trainingsdaten$Kultur_nachher)))

# Absolute Übergangsmatrix
matrix_training_absolut <- table(
  factor(
    trainingsdaten$Kultur_vorher,
    levels = kulturcodes_training),
  factor(
    trainingsdaten$Kultur_nachher,
    levels = kulturcodes_training))

# Rückwärtswahrscheinlichkeiten berechnen
matrix_training_rueckwaerts <- prop.table(
  matrix_training_absolut,
  margin = 2)

# Nicht berechenbare Wahrscheinlichkeiten kennzeichnen
matrix_training_rueckwaerts[
  is.nan(matrix_training_rueckwaerts)
] <- NA_real_

# Kontrolle
dim(matrix_training_rueckwaerts)

all(
  abs(colSums(matrix_training_rueckwaerts) - 1) < 1e-10,
  na.rm = TRUE)

# 5. Kulturarten für 2021 prognostizieren --------------------------------------
# 5.1 Unterschiedliche Kulturcodes von 2022 bestimmen
codes_2022 <- sort(unique(
  validierungsdaten$Kultur_nachher))

# Top-3-Prognose für jeden Kulturcode berechnen
prognosen <- bind_rows(
  lapply(codes_2022, function(code) {
    
    markov_prognose(
      code,
      matrix_training_rueckwaerts,
      top_n = 3) |>
      mutate(Kultur_2022 = code)}))

# Ergebnis kontrollieren
head(prognosen, 15)

# 5.2 Prognosen ins Wide-Format bringen
prognosen_wide <- prognosen |>
  filter(!is.na(Rang)) |>
  select(
    Kultur_2022,
    Rang,
    Prognose_BLW,
    Wahrscheinlichkeit) |>
  pivot_wider(
    names_from = Rang,
    values_from = c(
      Prognose_BLW,
      Wahrscheinlichkeit))

View(prognosen_wide)

# 5.3 Prognosen mit Validierungsdaten verknüpfen
validierung <- validierungsdaten |>
  rename(
    Kultur_2021 = Kultur_vorher,
    Kultur_2022 = Kultur_nachher) |>
  left_join(
    prognosen_wide,
    by = "Kultur_2022")

# Ergebnis kontrollieren
View(validierung)

# Anzahl Punkte kontrollieren
nrow(validierung)

# 6. Prognosen mit tatsächlichen Kulturen vergleichen --------------------------
validierung <- validierung |>
  mutate(
    # Prüfen, ob eine Prognose möglich war
    Prognose_moeglich = !is.na(Prognose_BLW_1),
    
    # Wahrscheinlichste Kultur korrekt?
    Treffer_Top1 = Kultur_2021 %in% integer(0) |
      coalesce(Kultur_2021 == Prognose_BLW_1, FALSE),
    
    # Tatsächliche Kultur unter den ersten zwei?
    Treffer_Top2 = Treffer_Top1 |
      coalesce(Kultur_2021 == Prognose_BLW_2, FALSE),
    
    # Tatsächliche Kultur unter den ersten drei?
    Treffer_Top3 = Treffer_Top2 |
      coalesce(Kultur_2021 == Prognose_BLW_3, FALSE))

# 7. Referenzmodell berechnen --------------------------------------------------
# Das Referenzmodell geht davon aus, dass sich die Kultur zwischen 2021 und 2022 nicht verändert hat.
# so kann validiert werden, ob das Markov-Modell gegenüber dieser einfachen Annahme tatsächlich einen Mehrwert bietet.
validierung <- validierung |>
  mutate(
    Prognose_Referenz = Kultur_2022,
    Treffer_Referenz = Kultur_2021 == Prognose_Referenz)

# 8. Trefferquoten berechnen -----------------------------
genauigkeit <- validierung |>
  summarise(
    Anzahl_Punkte = n(),
    Anzahl_Prognosen = sum(Prognose_moeglich),
    Keine_Prognose = sum(!Prognose_moeglich),
    Referenz = mean(Treffer_Referenz) * 100,
    Top1 = mean(Treffer_Top1) * 100,
    Top2 = mean(Treffer_Top2) * 100,
    Top3 = mean(Treffer_Top3) * 100)

print(genauigkeit, width = Inf)

# 9. Visualisierung der Modellvalidierung ----------------
# 9.1 Allgemeine Prognosegenauigkeit
genauigkeit_long <- genauigkeit |>
  select(Referenz, Top1, Top2, Top3) |>
  pivot_longer(
    cols = everything(),
    names_to = "Modell",
    values_to = "Trefferquote") |>
  mutate(
    Modell = factor(
      Modell,
      levels = c("Referenz", "Top1", "Top2", "Top3"),
      labels = c("Referenzmodell", "Top 1", "Top 2", "Top 3")))

plot_genauigkeit <- ggplot(
  genauigkeit_long,
  aes(x = Modell, y = Trefferquote, fill = Modell)) +
  geom_col(width = 0.65) +
  geom_text(
    aes(label = sprintf("%.1f %%", Trefferquote)),
    vjust = -0.5,
    size = 4) +
  scale_fill_manual(
    values = c(
      "Referenzmodell" = "grey60",
      "Top 1" = "#a1d99b",
      "Top 2" = "#41ab5d",
      "Top 3" = "#006d2c")) +
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 10),
    labels = function(x) paste0(x, " %")) +
  labs(
    title = "Modellvalidierung – Kanton Zürich",
    subtitle = "Rückwärtsrekonstruktion der Kulturarten für 2021",
    x = NULL,
    y = "Trefferquote") +
  theme_minimal() +
  theme(
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank())

print(plot_genauigkeit)

# 9.2 Prognosegenauigkeit pro Kulturart
genauigkeit_kultur <- validierung |>
  group_by(Kultur_2021) |>
  summarise(
    Anzahl = n(),
    Referenz = mean(Treffer_Referenz) * 100,
    Top1 = mean(Treffer_Top1) * 100,
    Top2 = mean(Treffer_Top2) * 100,
    Top3 = mean(Treffer_Top3) * 100,
    .groups = "drop") |>
  arrange(desc(Anzahl))

# Kulturartenklassifikation einlesen
klassen <- read.csv2(
  here::here(
    "Analyse",
    "Kulturflaechen_Nutzungskategorien_zugeordnet.csv"),
  fileEncoding = "UTF-8-BOM")

klassen$blw_nr <- as.integer(klassen$blw_nr)

# Kulturnamen ergänzen
genauigkeit_kultur <- genauigkeit_kultur |>
  left_join(
    klassen |> select(blw_nr, blw_name),
    by = c("Kultur_2021" = "blw_nr"))

# Die 15 häufigsten Kulturarten anzeigen
print(
  head(genauigkeit_kultur, 15),
  width = Inf)

# 9.3 Genauigkeit bei stabilen und wechselnden Kulturen
genauigkeit_wechsel <- validierung |>
  mutate(
    Nutzungswechsel = if_else(
      Kultur_2021 == Kultur_2022,
      "Kein Wechsel",
      "Kulturartenwechsel")) |>
  group_by(Nutzungswechsel) |>
  summarise(
    Anzahl = n(),
    Referenz = mean(Treffer_Referenz) * 100,
    Top1 = mean(Treffer_Top1) * 100,
    Top2 = mean(Treffer_Top2) * 100,
    Top3 = mean(Treffer_Top3) * 100,
    .groups = "drop")

print(genauigkeit_wechsel, width = Inf)

# 9.4 Prognosegenauigkeit pro Kulturart visualisieren ----
genauigkeit_kultur_long <- genauigkeit_kultur |>
  slice_max(Anzahl, n = 15, with_ties = FALSE) |>
  mutate(
    Kultur = paste0(Kultur_2021, " – ", blw_name),
    Kultur = factor(Kultur, levels = rev(Kultur))) |>
  pivot_longer(
    cols = c(Top1, Top2, Top3),
    names_to = "Modell",
    values_to = "Trefferquote")

plot_genauigkeit_kultur <- ggplot(
  genauigkeit_kultur_long,
  aes(
    x = Kultur,
    y = Trefferquote,
    fill = Modell)) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7) +
  scale_fill_manual(
    values = c(
      "Top1" = "#a1d99b",
      "Top2" = "#41ab5d",
      "Top3" = "#006d2c"
    ),
    labels = c("Top 1", "Top 2", "Top 3")) +
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 10),
    labels = function(x) paste0(x, " %")) +
  coord_flip() +
  labs(
    title = "Prognosegenauigkeit nach Kulturart",
    subtitle = "Die 15 häufigsten Kulturarten im Jahr 2021",
    x = NULL,
    y = "Trefferquote",
    fill = "Prognose") +
  theme_minimal() +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "bottom")

print(plot_genauigkeit_kultur)

# 9.5 Genauigkeit bei Kulturartenwechseln visualisieren ---
genauigkeit_wechsel_long <- genauigkeit_wechsel |>
  pivot_longer(
    cols = c(Referenz, Top1, Top2, Top3),
    names_to = "Modell",
    values_to = "Trefferquote") |>
  mutate(
    Modell = factor(
      Modell,
      levels = c("Referenz", "Top1", "Top2", "Top3"),
      labels = c("Referenzmodell", "Top 1", "Top 2", "Top 3")))

plot_genauigkeit_wechsel <- ggplot(
  genauigkeit_wechsel_long,
  aes(
    x = Modell,
    y = Trefferquote,
    fill = Nutzungswechsel)) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7) +
  geom_text(
    aes(label = sprintf("%.1f %%", Trefferquote)),
    position = position_dodge(width = 0.8),
    vjust = -0.5,
    size = 3.5) +
  scale_fill_manual(
    values = c(
      "Kein Wechsel" = "#a1d99b",
      "Kulturartenwechsel" = "#006d2c")) +
  scale_y_continuous(
    breaks = seq(0, 100, 10),
    labels = function(x) paste0(x, " %"),
    expand = expansion(mult = c(0, 0.08))) +
  labs(
    title = "Prognosegenauigkeit bei Kulturartenwechseln",
    subtitle = "Modellvalidierung Zürich 2021",
    x = NULL,
    y = "Trefferquote",
    fill = NULL) +
  theme_minimal() +
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "bottom")

print(plot_genauigkeit_wechsel)

# 9.6 Konfusionsmatrix erstellen -------------------------
# Die 15 häufigsten Kulturarten auswählen
top_15 <- genauigkeit_kultur |>
  slice_max(Anzahl, n = 15, with_ties = FALSE) |>
  pull(Kultur_2021)

# Absolute Konfusionsmatrix berechnen
konfusionsmatrix <- validierung |>
  filter(Prognose_moeglich) |>
  count(
    Kultur_2021,
    Prognose_BLW_1,
    name = "Anzahl")

View(konfusionsmatrix)

# Relative Konfusionsmatrix berechnen
konfusionsmatrix_rel <- konfusionsmatrix |>
  group_by(Kultur_2021) |>
  mutate(
    Anteil = Anzahl / sum(Anzahl)
  ) |>
  ungroup() |>
  complete(
    Kultur_2021,
    Prognose_BLW_1 = union(Prognose_BLW_1, top_15),
    fill = list(Anzahl = 0, Anteil = 0))
# Konfusionsmatrix als Heatmap darstellen
plot_konfusionsmatrix <- konfusionsmatrix_rel |>
  filter(
    Kultur_2021 %in% top_15,
    Prognose_BLW_1 %in% top_15) |>
  mutate(
    Kultur_2021 = factor(
      Kultur_2021, levels = rev(top_15)),
    Prognose_BLW_1 = factor(
      Prognose_BLW_1, levels = top_15),
    
    # Einteilung in 10%-Klassen
    Klasse = cut(
      Anteil * 100,
      breaks = seq(0, 100, 10),
      include.lowest = TRUE,
      labels = c(
        "0–10%", "10.1–20%", "20.1–30%", "30.1–40%",
        "40.1–50%", "50.1–60%", "60.1–70%", "70.1–80%",
        "80.1–90%", "90.1–100%"))) |>
  ggplot(aes(
    x = Prognose_BLW_1,
    y = Kultur_2021,
    fill = Klasse)) +
  geom_tile(
    color = "white",
    show.legend = TRUE) +
  geom_text(
    aes(
      label = sprintf("%.1f", Anteil * 100),
      color = Anteil > 0.5),
    size = 2.5) +
  scale_color_manual(
    values = c("FALSE" = "black", "TRUE" = "white"),
    guide = "none") +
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
      "90.1–100%" = "#002d13"),
    drop = FALSE,
    na.value = "grey80",
    name = "Anteil") +
  scale_x_discrete(
    position = "top",
    drop = FALSE) +
  scale_y_discrete(drop = FALSE) +
  coord_equal() +
  labs(
    title = "Konfusionsmatrix – Modellvalidierung Zürich",
    subtitle = "Top-1-Prognose für 2021",
    x = "Prognostizierte Kultur",
    y = "Tatsächliche Kultur") +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.text.x.top = element_text(
      angle = 90,
      hjust = 1,
      vjust = 0.5))

print(plot_konfusionsmatrix)

# 9.7 Modellvalidierung nach Nutzungskategorien ---------
# 9.7.1 Kulturarten zu Nutzungskategorien zusammenfassen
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

# 9.7.2 Wahrscheinlichkeiten nach Nutzungsgruppe zusammenfassen
prognosen_gruppen <- bind_rows(
  lapply(codes_2022, function(code) {
    
    markov_rueckwaerts(
      code,
      matrix_training_rueckwaerts) |>
      as_tibble() |>
      mutate(Kultur_2022 = code)})) |>
  left_join(
    klassen_gruppen,
    by = c("BLW_Code" = "blw_nr")) |>
  group_by(Kultur_2022, Nutzungsgruppe) |>
  summarise(
    Wahrscheinlichkeit = sum(Wahrscheinlichkeit),
    .groups = "drop")

View(prognosen_gruppen)

# 9.7.3 Wahrscheinlichste Nutzungsgruppe auswählen
prognose_gruppen_top1 <- prognosen_gruppen |>
  group_by(Kultur_2022) |>
  slice_max(
    Wahrscheinlichkeit,
    n = 1,
    with_ties = FALSE) |>
  ungroup() |>
  rename(
    Prognose_Gruppe = Nutzungsgruppe,
    Wahrscheinlichkeit_Gruppe = Wahrscheinlichkeit)

View(prognose_gruppen_top1)

# 9.7.4 Prognosen mit tatsächlicher Nutzung vergleichen
validierung_gruppen <- validierung |>
  left_join(
    klassen_gruppen,
    by = c("Kultur_2021" = "blw_nr")) |>
  rename(
    Gruppe_2021 = Nutzungsgruppe) |>
  left_join(
    klassen_gruppen,
    by = c("Kultur_2022" = "blw_nr")) |>
  rename(
    Gruppe_2022 = Nutzungsgruppe) |>
  left_join(
    prognose_gruppen_top1,
    by = "Kultur_2022") |>
  mutate(
    Treffer_Gruppe = coalesce(
      Gruppe_2021 == Prognose_Gruppe, FALSE),
    
    Treffer_Referenz_Gruppe =
      Gruppe_2021 == Gruppe_2022)

View(validierung_gruppen)

# 9.7.5 Genauigkeit auf Ebene der Nutzungskategorien
genauigkeit_gruppen <- validierung_gruppen |>
  summarise(
    Anzahl_Punkte = n(),
    Keine_Prognose = sum(is.na(Prognose_Gruppe)),
    Referenz = mean(Treffer_Referenz_Gruppe) * 100,
    Markov = mean(Treffer_Gruppe) * 100)

print(genauigkeit_gruppen, width = Inf)

# Genauigkeit pro Nutzungskategorie
genauigkeit_pro_gruppe <- validierung_gruppen |>
  group_by(Gruppe_2021) |>
  summarise(
    Anzahl = n(),
    Referenz = mean(Treffer_Referenz_Gruppe) * 100,
    Markov = mean(Treffer_Gruppe) * 100,
    .groups = "drop")

print(genauigkeit_pro_gruppe, width = Inf)

# 9.7.6 Prognosegenauigkeit nach Nutzungsgruppen darstellen
genauigkeit_gruppen_long <- genauigkeit_pro_gruppe |>
  pivot_longer(
    cols = c(Referenz, Markov),
    names_to = "Modell",
    values_to = "Trefferquote") |>
  mutate(
    Modell = factor(
      Modell,
      levels = c("Referenz", "Markov"),
      labels = c("Referenzmodell", "Markov-Modell")))

plot_genauigkeit_gruppen <- ggplot(
  genauigkeit_gruppen_long,
  aes(
    x = Gruppe_2021,
    y = Trefferquote,
    fill = Modell)) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7) +
  geom_text(
    aes(label = sprintf("%.1f %%", Trefferquote)),
    position = position_dodge(width = 0.8),
    vjust = -0.5,
    size = 3.5) +
  scale_fill_manual(
    values = c(
      "Referenzmodell" = "grey60",
      "Markov-Modell" = "#238b45")) +
  scale_y_continuous(
    breaks = seq(0, 100, 10),
    labels = function(x) paste0(x, " %"),
    expand = expansion(mult = c(0, 0.08))) +
  labs(
    title = "Prognosegenauigkeit nach Nutzungsgruppen",
    subtitle = "Modellvalidierung Zürich 2021",
    x = NULL,
    y = "Trefferquote",
    fill = NULL) +
  theme_minimal() +
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "bottom")

print(plot_genauigkeit_gruppen)

# Vergleich der Prognosen beider Modelle
validierung_gruppen |>
  summarise(
    Gleiche_Prognose = sum(
      Prognose_Gruppe == Gruppe_2022,
      na.rm = TRUE),
    Unterschiedliche_Prognose = sum(
      Prognose_Gruppe != Gruppe_2022,
      na.rm = TRUE),
    Keine_Prognose = sum(is.na(Prognose_Gruppe)))

# Unterschiedliche Prognosen beider Modelle untersuchen
vergleich_unterschiede <- validierung_gruppen |>
  filter(
    !is.na(Prognose_Gruppe),
    Prognose_Gruppe != Gruppe_2022) |>
  summarise(
    Anzahl = n(),
    Markov_korrekt = sum(Treffer_Gruppe),
    Referenz_korrekt = sum(Treffer_Referenz_Gruppe),
    Beide_falsch = sum(
      !Treffer_Gruppe & !Treffer_Referenz_Gruppe))

print(vergleich_unterschiede)

validierung_gruppen |>
  filter(
    !is.na(Prognose_Gruppe),
    Prognose_Gruppe != Gruppe_2022) |>
  count(
    Gruppe_2022,
    Prognose_Gruppe,
    Gruppe_2021,
    sort = TRUE) |>
  print(n = Inf)

# 9.8 Zusammenhang zwischen Wahrscheinlichkeit
# und tatsächlicher Trefferquote ------------------------
kalibrierung <- validierung |>
  filter(Prognose_moeglich) |>
  mutate(
    Klasse = cut(
      Wahrscheinlichkeit_1 * 100,
      breaks = seq(0, 100, 10),
      include.lowest = TRUE)) |>
  group_by(Klasse) |>
  summarise(
    Anzahl = n(),
    
    # Durchschnittliche prognostizierte Wahrscheinlichkeit
    Modellwahrscheinlichkeit = mean(
      Wahrscheinlichkeit_1) * 100,
    
    # Tatsächliche Trefferquote
    Trefferquote = mean(Treffer_Top1) * 100,
    
    # Differenz in Prozentpunkten
    Differenz = Trefferquote - Modellwahrscheinlichkeit,
    
    .groups = "drop")

print(kalibrierung, width = Inf)

plot_kalibrierung <- ggplot(
  kalibrierung,
  aes(
    x = Modellwahrscheinlichkeit,
    y = Trefferquote)) +
  # Referenzlinie einer perfekten Kalibrierung
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    color = "grey50") +
  geom_line(
    color = "#238b45",
    linewidth = 0.8) +
  geom_point(
    aes(size = Anzahl),
    color = "#238b45") +
  scale_x_continuous(
    breaks = seq(0, 100, 10),
    limits = c(0, 100)) +
  scale_y_continuous(
    breaks = seq(0, 100, 10),
    limits = c(0, 100)) +
  coord_equal() +
  labs(
    title = "Kalibrierung des Markov-Modells",
    subtitle = "Modellvalidierung Zürich 2021",
    x = "Modellwahrscheinlichkeit [%]",
    y = "Tatsächliche Trefferquote [%]",
    size = "Anzahl Punkte") +
  theme_minimal()

print(plot_kalibrierung)

# 9.8.3 Expected Calibration Error berechnen
ECE <- kalibrierung |>
  summarise(
    ECE = weighted.mean(
      abs(Differenz),
      w = Anzahl))

print(ECE)

# 10. Ergebnisse speichern -------------------------------
# Ausgabeordner für die Validierungsergebnisse
pfad_ausgabe <- here::here("Analyse", "Modellvalidierung_Zuerich")
dir.create(pfad_ausgabe, recursive = TRUE, showWarnings = FALSE)

# Allgemeine Prognosegenauigkeit
write.csv2(
  genauigkeit,
  file.path(pfad_ausgabe, "Prognosegenauigkeit.csv"),
  row.names = FALSE)

# Prognosegenauigkeit pro Kulturart
write.csv2(
  genauigkeit_kultur,
  file.path(pfad_ausgabe, "Genauigkeit_Kulturarten.csv"),
  row.names = FALSE)

# Genauigkeit bei Kulturartenwechseln
write.csv2(
  genauigkeit_wechsel,
  file.path(pfad_ausgabe, "Genauigkeit_Kulturartenwechsel.csv"),
  row.names = FALSE)

# Genauigkeit der Nutzungsgruppen
write.csv2(
  genauigkeit_gruppen,
  file.path(pfad_ausgabe, "Genauigkeit_Nutzungsgruppen.csv"),
  row.names = FALSE)

# Genauigkeit pro Nutzungsgruppe
write.csv2(
  genauigkeit_pro_gruppe,
  file.path(pfad_ausgabe, "Genauigkeit_pro_Nutzungsgruppe.csv"),
  row.names = FALSE)

# Relative Konfusionsmatrix
write.csv2(
  konfusionsmatrix_rel,
  file.path(pfad_ausgabe, "Konfusionsmatrix.csv"),
  row.names = FALSE)

# Kalibrierung
write.csv2(
  kalibrierung,
  file.path(pfad_ausgabe, "Kalibrierung.csv"),
  row.names = FALSE)

# Expected Calibration Error
write.csv2(
  ECE,
  file.path(pfad_ausgabe, "ECE.csv"),
  row.names = FALSE)

# Validierung auf Ebene der BLW-Kulturarten
saveRDS(
  validierung,
  file.path(pfad_ausgabe, "Validierung_Kulturarten.rds"))

# Validierung auf Ebene der Nutzungsgruppen
saveRDS(
  validierung_gruppen,
  file.path(pfad_ausgabe, "Validierung_Nutzungsgruppen.rds"))

# Verwendete Trainingsmatrix speichern
saveRDS(
  matrix_training_rueckwaerts,
  file.path(pfad_ausgabe, "Trainingsmatrix_Zuerich.rds"))

# Ausgabeordner für die Visualisierungen
pfad_visualisierung <- here::here("Visualisierungen", "Modellvalidierung_Zuerich")
dir.create(pfad_visualisierung,recursive = TRUE,showWarnings = FALSE)

# Allgemeine Prognosegenauigkeit
ggsave(
  file.path(pfad_visualisierung, "Prognosegenauigkeit.png"),
  plot = plot_genauigkeit,
  width = 20, height = 15,
  units = "cm", dpi = 300, bg = "white")

# Genauigkeit pro Kulturart
ggsave(
  file.path(pfad_visualisierung, "Genauigkeit_Kulturarten.png"),
  plot = plot_genauigkeit_kultur,
  width = 30, height = 22,
  units = "cm", dpi = 300, bg = "white")

# Genauigkeit bei Kulturartenwechseln
ggsave(
  file.path(pfad_visualisierung, "Genauigkeit_Kulturartenwechsel.png"),
  plot = plot_genauigkeit_wechsel,
  width = 22, height = 16,
  units = "cm", dpi = 300, bg = "white")

# Konfusionsmatrix
ggsave(
  file.path(pfad_visualisierung, "Konfusionsmatrix.png"),
  plot = plot_konfusionsmatrix,
  width = 25, height = 22,
  units = "cm", dpi = 300, bg = "white")

# Genauigkeit nach Nutzungsgruppen
ggsave(
  file.path(pfad_visualisierung, "Genauigkeit_Nutzungsgruppen.png"),
  plot = plot_genauigkeit_gruppen,
  width = 22, height = 16,
  units = "cm", dpi = 300, bg = "white")

# Kalibrierungsdiagramm
ggsave(
  file.path(pfad_visualisierung, "Kalibrierung.png"),
  plot = plot_kalibrierung,
  width = 20, height = 18,
  units = "cm", dpi = 300, bg = "white")
























