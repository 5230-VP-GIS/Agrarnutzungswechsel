# (Die jährlichen Nutzungshistorien mit den Anfangs- und Endkategorien der Arealstatistik vergleichen.
# – Zwischen folgenden Fällen unterscheiden:
#   - Vollständig stabil: Weder die Arealstatistik noch die jährlichen Kulturflächen zeigen einen Wechsel.
#   - Sichtbarer Wechsel: Die Arealstatistik zeigt eine Landnutzungsänderung, die durch die jährlichen Kulturflächen grundsätzlich bestätigt wird.
#   - Zeitlich nicht sichtbarer Wechsel: Die jährlichen Kulturflächen zeigen zwischenzeitliche Wechsel, die beim Endpunktvergleich nicht erkennbar sind.
#   - Abweichende Klassifikation: Die Datenquellen weisen unterschiedliche Landnutzungskategorien oder nicht übereinstimmende Veränderungen auf.
# - Fruchtfolgebedingte und andere Wechsel hinsichtlich ihrer Sichtbarkeit unterscheiden.)


# FF-AG-1c: Simulierter Vergleich der BLW-Nutzungskategorien 2019 und 2025.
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

# Spaltennamen mit und ohne X vor der Jahreszahl vereinheitlichen.
names(as_kf) <- sub("^X(?=20[0-9]{2}_)", "", names(as_kf), perl = TRUE)

attribute <- c("Erscheinung", "Dauer", "Fruchtfolge")
spalten_pro_jahr <- as.vector(outer(jahre, attribute, paste, sep = "_"))
fehlend <- setdiff(c("RELI", spalten_pro_jahr), names(as_kf))
if (length(fehlend)) {
  stop("Fehlende Spalten: ", paste(fehlend, collapse = ", "))}

punkte <- as_kf |> mutate(RELI = as.character(RELI))
if (anyNA(punkte$RELI) || anyDuplicated(punkte$RELI) > 0L) {
  stop("RELI muss pro Stichprobenpunkt eindeutig und vollständig sein.")}

# 2. Jährliche BLW-Daten ins Long-Format bringen -------------------------------
blw_lang <- punkte |>
  select(RELI, all_of(spalten_pro_jahr)) |>
  pivot_longer(
    cols = all_of(spalten_pro_jahr),
    names_to = c("jahr", ".value"),
    names_pattern = "^(20[0-9]{2})_(Erscheinung|Dauer|Fruchtfolge)$") |>
  mutate(
    jahr = as.integer(jahr),
    across(all_of(attribute), ~ na_if(tolower(trimws(as.character(.x))), "")),
    nutzungsgruppe = case_when(
      Erscheinung %in% c("grasland (kunstwiese)", "kunstwiese") ~ "Kunstwiese",
      Erscheinung %in% c("acker", "ackerland") ~ "Ackerland",
      Erscheinung %in% c("grasland", "dauergrünland", "dauergruenland") &
        Dauer %in% "dauerhaft" ~ "Dauergruenland",
      TRUE ~ NA_character_))

zuordnung <- blw_lang |>
  count(Erscheinung, Dauer, nutzungsgruppe, name = "anz_jahreswerte")

# 3. Wechsel zwischen aufeinanderfolgenden Jahren bestimmen --------------------
# Die Angaben im Kunstwiesenjahr bestimmen, ob der Übergang zwischen
# Ackerland und Kunstwiese als fruchtfolgebedingt eingestuft wird.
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
    wechsel_unklar = acker_kunstwiese & !wechsel_fruchtfolge) |>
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
    .groups = "drop") |>
  mutate(
    gleiche_endkategorie = startkategorie == endkategorie,
    wechseltyp = case_when(
      anz_jahre_mit_nutzung == 0L ~ "Kein Jahr mit zuordenbarer Nutzungsklasse",
      anz_jahre_mit_nutzung < length(jahre) ~ "Fehlende oder nicht zuordenbare Jahreswerte",
      unklar ~ "Unklarer Wechseltyp",
      fruchtfolge & andere ~ "Beide Wechseltypen",
      fruchtfolge ~ "Fruchtfolgebedingte Wechsel",
      andere ~ "Andere Wechsel",
      TRUE ~ "Ohne relevanten Wechsel"))

datenkontrolle <- punkte_auswertung |> count(wechseltyp, name = "anz_punkte")
print(datenkontrolle)

# Ein Punkt mit Lücken in mehreren Jahren wird in jedem betroffenen Jahr gezählt.
punkte_mit_luecken <- punkte_auswertung |>
  filter(anz_jahre_mit_nutzung > 0L, anz_jahre_mit_nutzung < length(jahre))

datenkontrolle_jahre <- blw_lang |>
  semi_join(punkte_mit_luecken, by = "RELI") |>
  group_by(jahr) |>
  summarise(
    anz_ohne_angabe = sum(is.na(Erscheinung)),
    anz_nicht_zuordenbar = sum(!is.na(Erscheinung) & is.na(nutzungsgruppe)),
    .groups = "drop")
print(datenkontrolle_jahre)

# 5. Diagrammdaten: Gesamtzahl und Teilmenge pro Kategorie ----------------------
wechseltypen <- c("Fruchtfolgebedingte Wechsel", "Andere Wechsel", "Beide Wechseltypen")
lueckenkategorie <- "Unterbrochene Zeitreihe"
balkentypen <- c("Alle Punkte der Kategorie", "Punkte mit gleicher Endkategorie")
formatiere_anzahl <- scales::label_number(accuracy = 1, big.mark = "’")

plot_daten <- punkte_auswertung |>
  filter(wechseltyp %in% wechseltypen) |>
  group_by(wechseltyp) |>
  summarise(
    anz_punkte = n(),
    anz_gleiche_endkategorie = sum(gleiche_endkategorie),
    .groups = "drop") |>
  complete(
    wechseltyp = wechseltypen,
    fill = list(anz_punkte = 0L, anz_gleiche_endkategorie = 0L)) |>
  mutate(wechseltyp = factor(wechseltyp, levels = wechseltypen)) |>
  arrange(wechseltyp)

print(plot_daten)

balken_daten <- plot_daten |>
  mutate(wechseltyp = as.character(wechseltyp)) |>
  pivot_longer(
    cols = c(anz_punkte, anz_gleiche_endkategorie),
    names_to = "balkentyp",
    values_to = "anzahl") |>
  mutate(
    balkentyp = recode(
      balkentyp,
      anz_punkte = balkentypen[1],
      anz_gleiche_endkategorie = balkentypen[2])) |>
  bind_rows(tibble::tibble(
    wechseltyp = lueckenkategorie,
    balkentyp = balkentypen[1],
    anzahl = nrow(punkte_mit_luecken))) |>
  mutate(
    wechseltyp = factor(wechseltyp, levels = c(wechseltypen, lueckenkategorie)),
    balkentyp = factor(balkentyp, levels = balkentypen))

# 6. Grafik -------------------------------------------------------------------
# Dieselbe Positionierung hält die Zahlen mittig über ihren Balken.
position_balken <- position_dodge(width = 0.78, preserve = "single")
farben <- setNames(c("#4F81B1", "#4F8754"), balkentypen)

diagramm <- ggplot(balken_daten, aes(x = wechseltyp, y = anzahl, fill = balkentyp)) +
  geom_col(position = position_balken, width = 0.70) +
  geom_text(
    aes(label = formatiere_anzahl(anzahl)),
    position = position_balken,
    vjust = -0.5,
    size = 3.8) +
  scale_x_discrete(labels = scales::label_wrap(18)) +
  scale_y_continuous(
    labels = formatiere_anzahl,
    expand = expansion(mult = c(0, 0.10), add = c(0, 0.5))) +
  scale_fill_manual(values = farben, breaks = balkentypen) +
  labs(
    title = "Nutzungswechsel und unterbrochene Zeitreihen",
    subtitle = sprintf(
      "Simulierter BLW-Endpunktvergleich %d und %d, Kanton Zürich",
      min(jahre), max(jahre)),
    caption = paste(
      "Grün zeigt die Teilmenge der blauen Balken mit gleicher Nutzungskategorie im ersten und letzten Jahr.",
      "Unterbrochene Zeitreihen enthalten mindestens ein Jahr mit und eines ohne zuordenbare Nutzungskategorie.",
      sep = "\n"),
    x = NULL,
    y = "Anzahl RELI-Punkte",
    fill = NULL) +
  theme_minimal() +
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "top",
    plot.title = element_text(face = "bold"),
    plot.caption = element_text(hjust = 0))

print(diagramm)

# Optional: Grafik speichern.
ggsave(here::here("Visualisierungen", "FF-AG-1c.png"),
       diagramm, width = 23, height = 14, units = "cm", dpi = 300)

