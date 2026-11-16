# (Die jährlichen Nutzungshistorien mit den Anfangs- und Endkategorien der Arealstatistik vergleichen.
# – Zwischen folgenden Fällen unterscheiden:
#   - Vollständig stabil: Weder die Arealstatistik noch die jährlichen Kulturflächen zeigen einen Wechsel.
#   - Sichtbarer Wechsel: Die Arealstatistik zeigt eine Landnutzungsänderung, die durch die jährlichen Kulturflächen grundsätzlich bestätigt wird.
#   - Zeitlich nicht sichtbarer Wechsel: Die jährlichen Kulturflächen zeigen zwischenzeitliche Wechsel, die beim Endpunktvergleich nicht erkennbar sind.
#   - Abweichende Klassifikation: Die Datenquellen weisen unterschiedliche Landnutzungskategorien oder nicht übereinstimmende Veränderungen auf.
# - Fruchtfolgebedingte und andere Wechsel hinsichtlich ihrer Sichtbarkeit unterscheiden.


# FF-AG-1c: Simulierter Vergleich der BLW-Nutzungskategorien 2017 und 2025.
# Für jeden RELI-Punkt die jährliche Abfolge der Nutzungskategorien auswerten.
# Je Wechseltyp den Anteil der Punkte mit identischen Endkategorien bestimmen.
# Grundlage sind die jährlichen BLW-Daten aus der verknüpften GPKG.

library(sf)
library(dplyr)
library(tidyr)
library(ggplot2)

pfad_areal_kultur <- here::here("data", "Arealstatistik_Kulturflaechen.gpkg")

jahre <- 2019:2025

# 1. Daten laden ---------------------------------------------------------------
as_kf <- st_read(pfad_areal_kultur, quiet = TRUE) |> st_drop_geometry()

# R/sf ergänzt teilweise ein X vor Spaltennamen, die mit einer Zahl beginnen.
# Deshalb X2017_Erscheinung -> 2017_Erscheinung normalisieren.
names(as_kf) <- sub("^X(?=20[0-9]{2}_)", "", names(as_kf), perl = TRUE)

attribute <- c("Erscheinung", "Dauer", "Fruchtfolge")
spalten_pro_jahr <- as.vector(outer(jahre, attribute, paste, sep = "_"))
fehlend <- setdiff(c("RELI", spalten_pro_jahr), names(as_kf))
if (length(fehlend)) {
  stop("Fehlende Spalten: ", paste(fehlend, collapse = ", "))
}

punkte <- as_kf |> mutate(RELI = as.character(RELI))
if (anyNA(punkte$RELI) || anyDuplicated(punkte$RELI) > 0L) {
  stop("RELI muss pro Stichprobenpunkt eindeutig und vollständig sein.")
}

# 2. Jährliche BLW-Daten ins Long-Format bringen -------------------------------
blw_lang <- punkte |>
  select(RELI, all_of(spalten_pro_jahr)) |>
  pivot_longer(
    cols = all_of(spalten_pro_jahr),
    names_to = c("jahr", ".value"),
    names_pattern = "^(20[0-9]{2})_(Erscheinung|Dauer|Fruchtfolge)$"
  ) |>
  mutate(
    jahr = as.integer(jahr),
    across(all_of(attribute), ~ na_if(tolower(trimws(as.character(.x))), "")),
    nutzungsgruppe = case_when(
      Erscheinung %in% c("grasland (kunstwiese)", "kunstwiese") ~ "Kunstwiese",
      Erscheinung %in% c("acker", "ackerland") ~ "Ackerland",
      Erscheinung %in% c("grasland", "dauergrünland", "dauergruenland") &
        Dauer %in% "dauerhaft" ~ "Dauergruenland",
      TRUE ~ NA_character_
    )
  )

# Kontrolle der Zuordnung, falls zusätzliche Bezeichnungen vorkommen.
zuordnung <- blw_lang |>
  count(Erscheinung, Dauer, nutzungsgruppe, name = "anz_jahreswerte")

# 3. Wechsel zwischen aufeinanderfolgenden Jahren bestimmen --------------------
# Für einen Wechsel Ackerland <-> Kunstwiese bestimmen die Angaben im
# Kunstwiesenjahr, ob der Wechsel als fruchtfolgebedingt eingestuft wird.
wechsel_lang <- blw_lang |>
  arrange(RELI, jahr) |>
  group_by(RELI) |>
  mutate(
    nutzung_vorjahr = lag(nutzungsgruppe),
    acker_kunstwiese =
      (nutzung_vorjahr %in% "Ackerland" & nutzungsgruppe %in% "Kunstwiese") |
      (nutzung_vorjahr %in% "Kunstwiese" & nutzungsgruppe %in% "Ackerland"),
    kunstwiese_in_fruchtfolge = nutzungsgruppe %in% "Kunstwiese" &
      Dauer %in% "temporär" & Fruchtfolge %in% "ja",
    wechsel_fruchtfolge = acker_kunstwiese &
      (kunstwiese_in_fruchtfolge | lag(kunstwiese_in_fruchtfolge, default = FALSE)),
    # Andere Wechsel führen von oder zu Dauergrünland.
    wechsel_andere = !is.na(nutzung_vorjahr) & !is.na(nutzungsgruppe) &
      xor(nutzung_vorjahr %in% "Dauergruenland", nutzungsgruppe %in% "Dauergruenland"),
    wechsel_unklar = acker_kunstwiese & !wechsel_fruchtfolge
  ) |>
  ungroup()

# 4. Pro RELI-Punkt die Endkategorien vergleichen ------------------------------
punkte_auswertung <- wechsel_lang |>
  group_by(RELI) |>
  summarise(
    anz_jahre_mit_nutzung = sum(!is.na(nutzungsgruppe)),
    startkategorie = first(nutzungsgruppe),
    endkategorie = last(nutzungsgruppe),
    fruchtfolge = any(wechsel_fruchtfolge),
    andere = any(wechsel_andere),
    unklar = any(wechsel_unklar),
    .groups = "drop"
  ) |>
  mutate(
    gleiche_endkategorie = startkategorie == endkategorie,
    wechseltyp = case_when(
      anz_jahre_mit_nutzung == 0L ~ "Kein Jahr mit zuordenbarer Nutzungsklasse",
      anz_jahre_mit_nutzung < length(jahre) ~ "Fehlende oder nicht zuordenbare Jahreswerte",
      unklar ~ "Unklarer Wechseltyp",
      fruchtfolge & andere ~ "Beide Wechseltypen",
      fruchtfolge ~ "Fruchtfolgebedingte Wechsel",
      andere ~ "Andere Wechsel",
      TRUE ~ "Ohne relevanten Wechsel"
    )
  )

datenkontrolle <- punkte_auswertung |> count(wechseltyp, name = "anz_punkte")
print(datenkontrolle)

# 5. Diagrammdaten: ein Balken pro Wechseltyp ----------------------------------
# Der Nenner umfasst alle vollständig auswertbaren Punkte des jeweiligen Typs.
# Der Zähler umfasst davon jene mit identischer Anfangs- und Endkategorie.
wechseltypen <- c("Fruchtfolgebedingte Wechsel", "Andere Wechsel", "Beide Wechseltypen")
formatiere_anzahl <- scales::label_number(accuracy = 1, big.mark = "’")

plot_daten <- punkte_auswertung |>
  filter(wechseltyp %in% wechseltypen) |>
  group_by(wechseltyp) |>
  summarise(
    anz_punkte = n(),
    anz_gleiche_endkategorie = sum(gleiche_endkategorie),
    anteil = anz_gleiche_endkategorie / anz_punkte,
    .groups = "drop"
  ) |>
  mutate(
    wechseltyp = factor(wechseltyp, levels = wechseltypen),
    beschriftung = sprintf(
      "%s\n%s von %s Punkten",
      scales::percent(anteil, accuracy = 0.1, decimal.mark = ",", suffix = " %"),
      formatiere_anzahl(anz_gleiche_endkategorie),
      formatiere_anzahl(anz_punkte))) |>
  arrange(wechseltyp)

if (nrow(plot_daten) == 0L) {
  stop("Für den gewählten Zeitraum gibt es keine auswertbaren Punkte mit bestimmbaren Wechseltypen.")
}
print(plot_daten)

anz_luecken <- sum(punkte_auswertung$wechseltyp == "Fehlende oder nicht zuordenbare Jahreswerte")
anz_unklar <- sum(punkte_auswertung$wechseltyp == "Unklarer Wechseltyp")

# 6. Grafik -------------------------------------------------------------------
diagramm <- ggplot(plot_daten, aes(x = wechseltyp, y = anteil)) +
  geom_col(width = 0.62, fill = "#4F81B1") +
  geom_text(aes(label = beschriftung), vjust = -0.5, size = 3.8) +
  scale_x_discrete(labels = scales::label_wrap(20)) +
  scale_y_continuous(
    breaks = seq(0, 1, 0.25),
    limits = c(0, 1),
    labels = scales::label_percent(suffix = " %"),
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    title = "Zwischenzeitliche Nutzungswechsel bei gleichen Endkategorien",
    subtitle = sprintf(
      "Simulierter BLW-Endpunktvergleich %d und %d, Kanton Zürich",
      min(jahre), max(jahre)
    ),
    caption = sprintf(
      paste(
        "Die erste Zahl zählt Punkte mit gleicher Nutzungskategorie im ersten und letzten Jahr.",
        "Die zweite Zahl zählt alle Punkte mit vollständiger Jahresreihe im jeweiligen Wechseltyp.",
        "Jeder RELI-Punkt zählt einmal, auch bei mehreren Wechseln.",
        "%s Punkte mit Jahreslücken oder nicht zuordenbaren Jahreswerten und",
        "%s Punkte mit unklarem Wechseltyp wurden ausgeschlossen.",
        sep = "\n"
      ),
      formatiere_anzahl(anz_luecken), formatiere_anzahl(anz_unklar)
    ),
    x = "Wechseltyp",
    y = "Anteil der Punkte mit gleicher Endkategorie"
  ) +
  theme_minimal() +
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold"),
    plot.caption = element_text(hjust = 0)
  )

print(diagramm)

# Optional: Grafik speichern.
ggsave(here::here("Visualisierungen", "FF-AG-1c.png"),
       diagramm, width = 23, height = 14, units = "cm", dpi = 300)
