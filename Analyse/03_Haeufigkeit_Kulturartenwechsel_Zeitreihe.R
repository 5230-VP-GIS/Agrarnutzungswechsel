# Zeitlicher Verlauf der BLW-Kulturarten je RELI-Punkt (2017–2025)
# Nur BLW-Daten – keine Arealstatistik in Filterung, Farben oder Diagramm.
# Farbzuordnung über "Erscheinung" aus Kulturflaechen_Nutzungskategorien_zugeordnet.csv.
# Ein Balken je Punkt, ein Feld je Jahr; vollständige Klassenlegende.

library(sf)
library(dplyr)
library(tidyr)
library(ggplot2)

# 0. Einstellungen ------------------------------------------------------------
pfad_kultur <- here::here("data", "Arealstatistik_Kulturflaechen.gpkg")
pfad_csv <- here::here("Analyse", "Kulturflaechen_Nutzungskategorien_zugeordnet.csv")
jahre <- 2017:2025
anz_punkte <- 100  # Inf = alle Punkte; bei vielen Punkten grosse PNG-Datei!

# 1. BLW-Daten und Klassifikationstabelle laden -------------------------------
as_kf <- st_read(pfad_kultur, quiet = TRUE) |>
  st_drop_geometry()

# "X2017_blw_nr" und "2017_blw_nr" einheitlich benennen.
names(as_kf) <- sub("^X(?=20[0-9]{2}_)", "", names(as_kf), perl = TRUE)

# CSV-Spalten als Text laden; dadurch gehen keine Klassencodes verloren.
klassifikation <- read.csv(
  pfad_csv, sep = ";", colClasses = "character", fileEncoding = "UTF-8-BOM"
)

# Benötigte Attribute prüfen. Jahres-Erscheinung aus dem GeoPackage
# ist NICHT mehr nötig: die Zuordnung kommt vollständig aus der CSV.
attribute <- c("blw_nr", "blw_name")
spalten_pro_jahr <- as.vector(outer(jahre, attribute, paste, sep = "_"))
fehlend <- setdiff(c("RELI", spalten_pro_jahr), names(as_kf))
if (length(fehlend)) stop("Fehlende GeoPackage-Spalten: ", paste(fehlend, collapse = ", "))
fehlend_csv <- setdiff(c("blw_nr", "blw_name", "Erscheinung"), names(klassifikation))
if (length(fehlend_csv)) stop("Fehlende CSV-Spalten: ", paste(fehlend_csv, collapse = ", "))

# In der CSV sind Nummern z. B. "513", im GPKG "0513".
# Für die Zuordnung werden führende Nullen entfernt –
# die Originalnummer bleibt für die Beschriftung erhalten.
klassifikation <- klassifikation |>
  mutate(
    code_join = sub("^0+(?=[0-9])", "", trimws(blw_nr), perl = TRUE),
    blw_name = na_if(trimws(blw_name), ""),
    Erscheinung = na_if(trimws(Erscheinung), "")
  )

# Jede Klassennummer darf in der Zuordnung nur einmal vorkommen.
if (anyDuplicated(klassifikation$code_join)) {
  stop("Die CSV enthält doppelte BLW-Klassennummern; bitte zuerst prüfen.")
}

# 2. Nur Punkte mit mindestens einem BLW-Kulturarteneintrag -------------------
blw_nr_spalten <- paste0(jahre, "_blw_nr")
anzahl_vorher <- nrow(as_kf)
as_kf <- as_kf |>
  filter(if_any(all_of(blw_nr_spalten),
                ~ !is.na(.x) & trimws(as.character(.x)) != ""))
cat("Punkte mit BLW-Eintrag:", nrow(as_kf), "von", anzahl_vorher, "\n")
if (!nrow(as_kf)) stop("Keine Punkte mit BLW-Einträgen vorhanden.")

if (is.infinite(anz_punkte)) {
  punkte <- as_kf
} else {
  punkte <- slice_head(as_kf, n = anz_punkte)
}
punkte <- punkte |>
  mutate(punkt = row_number(), RELI = as.character(RELI))

# 3. Jahreswerte ins Long-Format bringen und CSV zuordnen ---------------------
blw_lang <- punkte |>
  select(punkt, RELI, all_of(spalten_pro_jahr)) |>
  pivot_longer(
    cols = all_of(spalten_pro_jahr),
    names_to = c("jahr", ".value"),
    names_pattern = "^(20[0-9]{2})_(blw_nr|blw_name)$"
  ) |>
  mutate(
    jahr = as.integer(jahr),
    blw_nr = na_if(trimws(as.character(blw_nr)), ""),
    blw_name = na_if(trimws(as.character(blw_name)), ""),
    code_join = sub("^0+(?=[0-9])", "", blw_nr, perl = TRUE)
  ) |>
  left_join(
    klassifikation |>
      select(code_join, name_csv = blw_name, Erscheinung),
    by = "code_join"
  ) |>
  mutate(
    # Exakte BLW-Nummer bleibt als eigene Kategorie für die Legende erhalten.
    farbklasse = if_else(is.na(blw_nr), "Keine Daten", paste0("BLW_", blw_nr)),
    beschriftung = coalesce(blw_nr, ""),
    # CSV-Erscheinung steuert allein die Farbgruppe.
    # Spezialformen werden vor den allgemeinen Begriffen geprüft.
    nutzungsgruppe = case_when(
      is.na(blw_nr) ~ "Keine Daten",
      is.na(Erscheinung) ~ "Sonstige",
      grepl("kunstwiese", Erscheinung, ignore.case = TRUE) ~ "Kunstwiese",
      grepl("^grasland", Erscheinung, ignore.case = TRUE) ~ "Dauergruenland",
      grepl("^acker", Erscheinung, ignore.case = TRUE) ~ "Ackerland",
      TRUE ~ "Sonstige"
    ),
    # Bezeichnung bevorzugt aus der CSV, sonst aus den GPKG-Jahresattributen.
    klassenname = coalesce(name_csv, blw_name)
  )

# Kontrolle: vorhandene BLW-Nummern ohne Zuordnung in der CSV
nicht_zugeordnet <- blw_lang |>
  filter(!is.na(blw_nr), is.na(Erscheinung)) |>
  distinct(blw_nr) |>
  arrange(blw_nr)
if (nrow(nicht_zugeordnet)) {
  message("Achtung: CSV-Erscheinung fehlt für: ",
          paste(nicht_zugeordnet$blw_nr, collapse = ", "))
}

# Kontrolle: eine Klasse sollte nicht mehreren Erscheinung-Gruppen angehören.
konflikte <- blw_lang |>
  filter(!is.na(blw_nr)) |>
  distinct(blw_nr, nutzungsgruppe) |>
  count(blw_nr, name = "anzahl_gruppen") |>
  filter(anzahl_gruppen > 1)
if (nrow(konflikte)) {
  warning("Einige BLW-Nummern haben mehrere Farbgruppen; CSV prüfen.")
}

# 4. Farben und vollständige Legende ------------------------------------------
farben_gruppen <- c(
  Ackerland = "#D9B38C",       # Hellbraun
  Kunstwiese = "#B8D9A3",      # Hellgrün
  Dauergruenland = "#4F8754",  # Dunkelgrün
  Sonstige = "#A8B7C5",        # Graublau
  `Keine Daten` = "#CCCCCC"    # Grau
)

# Für jede BLW-Nummer eine Farbgruppe aus der CSV zuordnen.
# Verschiedene BLW-Klassen können dieselbe Farbe haben.
namen_blw <- blw_lang |>
  filter(!is.na(blw_nr), !is.na(klassenname)) |>
  distinct(farbklasse, .keep_all = TRUE) |>
  select(farbklasse, klassenname) |>
  tibble::deframe()

klassen <- unique(blw_lang$farbklasse)
gruppen_pro_klasse <- blw_lang |>
  filter(farbklasse != "Keine Daten") |>
  distinct(farbklasse, .keep_all = TRUE) |>
  select(farbklasse, nutzungsgruppe) |>
  tibble::deframe()

farben <- setNames(vapply(klassen, function(x) {
  if (x == "Keine Daten") return(unname(farben_gruppen["Keine Daten"]))
  gruppe <- unname(gruppen_pro_klasse[x])
  if (is.na(gruppe) || !(gruppe %in% names(farben_gruppen))) gruppe <- "Sonstige"
  unname(farben_gruppen[gruppe])
}, character(1)), klassen)


# Legendenbeschriftung: Nur Klassennummer und Klassenname
legenden_label <- function(x) {
  
  # Fehlende Werte weiterhin als "Keine Daten" anzeigen
  if (x == "Keine Daten") {
    return("Keine Daten")
  }
  
  # Präfix "BLW_" entfernen, damit nur die Nummer bleibt
  nr <- sub("^BLW_", "", x)
  
  # Passenden Klassennamen aus der Zuordnung abrufen
  name <- unname(namen_blw[x])
  
  # Klassennummer und Klassenname zusammensetzen
  if (length(name) == 1 && !is.na(name)) {
    return(paste0(nr, " – ", name))
  }
  
  # Falls kein Klassenname vorhanden ist,
  # nur die Klassennummer anzeigen
  return(nr)}


# 5. Diagramm – ein BLW-Balken pro RELI-Punkt ---------------------------------
diagramm <- ggplot(blw_lang, aes(x = jahr, y = punkt, fill = farbklasse)) +
  geom_tile(width = 0.98, height = 0.85, colour = "white", linewidth = 0.2) +
  geom_text(aes(label = beschriftung), size = 2.4, colour = "black") +
  scale_x_continuous(
    breaks = jahre,
    limits = c(min(jahre) - 0.5, max(jahre) + 0.5),
    expand = c(0, 0)
  ) +
  scale_y_reverse(
    breaks = punkte$punkt,
    labels = punkte$RELI,
    expand = expansion(add = 0.6)
  ) +
  scale_fill_manual(
    name = "BLW-Nutzungsklassen",
    values = farben,
    breaks = names(farben),
    labels = vapply(names(farben), legenden_label, character(1)),
    guide = guide_legend(ncol = 1, direction = "vertical")
  ) +
  labs(
    title = "Landwirtschaftliche Kulturflächen 2017–2025",
    subtitle = "Jährliche BLW-Kulturart je RELI-Punkt; Farben gemäss Erscheinung aus CSV",
    x = "Jahr", y = "RELI-Punktnummer"
  ) +
  theme_minimal() +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "right",
    legend.title = element_text(face = "bold"),
    legend.text = element_text(size = 8)
  )

print(diagramm)

# 6. PNG speichern ------------------------------------------------------------
anzahl_punkte <- nrow(punkte)
bildhoehe <- max(18, anzahl_punkte * 0.4 + 4)  # cm

dir.create(here::here("Visualisierungen"), showWarnings = FALSE, recursive = TRUE)
ggsave(
  filename = here::here("Visualisierungen", "FF-AG-1a.png"),
  plot = diagramm,
  width = 26,
  height = bildhoehe,
  units = "cm",
  dpi = 300,
  limitsize = FALSE,
  bg = "white")
