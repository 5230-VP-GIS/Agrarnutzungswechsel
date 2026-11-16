# Für jeden Punkt die jährliche Abfolge der Nutzungskategorien erstellen.
# - Zwei Betrachtungsweisen unterscheiden:
#   - Kulturartenbasierte Betrachtung: Ackerkulturen, temporäre Kunstwiesen und Dauergrünland werden differenziert betrachtet, um Wechsel der landwirtschaftlichen Nutzung sichtbar zu machen.
#   – Inventarkonforme Betrachtung: Die Kulturarten werden gemäss der Schweizer Inventarmethodik den IPCC-Landnutzungskategorien Cropland (Ackerland) und Grassland (Grünland) zugeordnet. Temporäre Kunstwiesen innerhalb regulärer Ackerfruchtfolgen werden dabei als Cropland behandelt.
# - Die Häufigkeit der Wechsel pro Punkt sowie den Anteil der Punkte mit mindestens einem Wechsel bestimmen.
# - Unterschiede zwischen den beiden Betrachtungsweisen auswerten.

library(sf)
library(dplyr)
library(tidyr)
library(ggplot2)
library(readxl)

pfad_areal_kultur <- here::here("data", "Arealstatistik_Kulturflaechen.gpkg")
pfad_as_klassen   <- here::here("Analyse", "Variablen_Arealstatistik.xlsx")

jahre <- 2017:2025
anz_punkte <- 100  # Für alle 172'886 Punkte: Inf (aber Diagramm wird unlesbar/gross)

# 1. Daten laden ---------------------------------------------------

as_kf <- st_read(pfad_areal_kultur, quiet = TRUE) |>
  st_drop_geometry()

# Nur landwirtschaftliche Punkte berücksichtigen
# Landwirtschaftliche Klassen der Arealstatistik AS18_72
landwirtschaft_as72 <- c(41, 42, 43, 44)

# Nur Punkte mit diesen Nutzungsklassen behalten
as_kf <- as_kf |>
  filter(AS18_72 %in% landwirtschaft_as72)

# Kontrolle: Anzahl verbleibender Punkte
cat("Landwirtschaftliche Punkte:", nrow(as_kf), "\n")

# R/sf ergänzt teilweise ein X vor Spaltennamen, die mit einer Zahl beginnen.
# Deshalb X2017_blw_nr -> 2017_blw_nr normalisieren.
names(as_kf) <- sub("^X(?=20[0-9]{2}_)", "", names(as_kf), perl = TRUE)

benoetigt <- c("RELI", "AS18_72", "AS18_17")
fehlend <- setdiff(benoetigt, names(as_kf))
if (length(fehlend)) stop("Fehlende Arealstatistik-Spalten: ", paste(fehlend, collapse = ", "))

# Die ersten zwei Attribute liefern die Kulturart und ihre Bezeichnung.
# Erscheinung wird nur für die Farbgebung verwendet (nicht als eigener Balken).
attribute <- c("blw_nr", "blw_name", "Erscheinung")
spalten_pro_jahr <- as.vector(outer(jahre, attribute, paste, sep = "_"))
fehlend <- setdiff(spalten_pro_jahr, names(as_kf))
if (length(fehlend)) {
  stop("Fehlende BLW-Jahresspalten: ", paste(fehlend, collapse = ", "))}

if (is.infinite(anz_punkte)) {
  punkte <- as_kf
  } else {punkte <- slice_head(as_kf, n = anz_punkte)}
punkte <- punkte |> mutate(punkt = row_number(), RELI = as.character(RELI))

# 2. Jährliche BLW-Daten ins Long-Format bringen ------------------------------
blw_lang <- punkte |>
  select(punkt, RELI, all_of(spalten_pro_jahr)) |>
  pivot_longer(
    cols = all_of(spalten_pro_jahr),
    names_to = c("jahr", ".value"),
    names_pattern = "^(20[0-9]{2})_(blw_nr|blw_name|Erscheinung)$") |>
  mutate(
    jahr = as.integer(jahr),
    across(all_of(attribute), as.character),
    across(all_of(attribute), ~ na_if(trimws(.x), "")),
    # Vollständige BLW-Klasse direkt aus der neuen GPKG verwenden.
    farbklasse_blw = if_else(is.na(blw_nr), "Keine Daten", paste0("BLW_", blw_nr)),
    # Die Zuordnung basiert jetzt auf den expliziten Attributen –
    # nicht mehr auf Suchbegriffen im Kulturartnamen.
    nutzungsgruppe = case_when(
      is.na(Erscheinung) ~ "Keine Daten",
      grepl("kunstwiese", Erscheinung, ignore.case = TRUE) ~ "Kunstwiese",
      grepl("grasland|grünland", Erscheinung, ignore.case = TRUE) ~ "Dauergruenland",
      grepl("acker", Erscheinung, ignore.case = TRUE) ~ "Ackerland",
      TRUE ~ "Sonstige"))

# 3. Arealstatistik-Referenzklassen -------------------------------------------
# AS18_72 / AS18_17 für jedes BLW-Jahr identisch anzeigen.
# Keine jährliche Arealstatistik-Zeitreihe daraus ableiten!
as_lang <- punkte |>
  select(punkt, RELI, AS18_72, AS18_17) |>
  crossing(jahr = jahre)

# 4. Diagrammdaten: drei Balken pro Punkt -------------------------------------
# Jeder Punkt erhält einen Block mit vier Y-Einheiten:
# 1 = AS18_72, 2 = AS18_17, 3 = BLW; die vierte Einheit bleibt als Abstand frei.
plot_as72 <- as_lang |>
  transmute(punkt, RELI, jahr, typ = "AS18_72",
            beschriftung = coalesce(as.character(AS18_72), ""),
            farbklasse = if_else(is.na(AS18_72), "Keine Daten", paste0("AS18_72_", AS18_72)),
            y = (punkt - 1) * 4 + 1)

plot_as17 <- as_lang |>
  transmute(punkt, RELI, jahr, typ = "AS18_17",
            beschriftung = coalesce(as.character(AS18_17), ""),
            farbklasse = if_else(is.na(AS18_17), "Keine Daten", paste0("AS18_17_", AS18_17)),
            y = (punkt - 1) * 4 + 2)

plot_blw <- blw_lang |>
  transmute(punkt, RELI, jahr, typ = "BLW",
            beschriftung = coalesce(blw_nr, ""),
            farbklasse = farbklasse_blw,
            y = (punkt - 1) * 4 + 3)

# Nur diese drei Datensätze zusammenführen: keine zusätzlichen Balken
# für Erscheinung/Dauer oder Fruchtfolge.
plot_daten <- bind_rows(plot_as72, plot_as17, plot_blw)

# 5. Klassennamen der Arealstatistik ------------------------------------------
lade_namen <- function(sheet) {
  read_excel(pfad_as_klassen, sheet = sheet) |>
    filter(!is.na(CODE), !is.na(LABEL_DE)) |>
    mutate(CODE = as.character(CODE)) |>
    distinct(CODE, .keep_all = TRUE) |>
    select(CODE, LABEL_DE) |>
    tibble::deframe()}
namen_as72 <- lade_namen("Codes AS_72")
namen_as17 <- lade_namen("Codes AS_17")

# BLW-Namen sind schon im GPKG vorhanden: separate CSV nicht mehr nötig.
namen_blw <- blw_lang |>
  filter(!is.na(blw_nr), !is.na(blw_name)) |>
  distinct(blw_nr, .keep_all = TRUE) |>
  select(blw_nr, blw_name) |>
  tibble::deframe()

farben_gruppen <- c(
  Ackerland = "#D9B38C",
  Kunstwiese = "#B8D9A3",
  Dauergruenland = "#4F8754",
  Sonstige = "#A8B7C5",
  `Keine Daten` = "#CCCCCC")

# AS-Kategorien wie im ursprünglichen Skript über Klassennamen einfärben.
# BLW-Gruppen aus Erscheinung, nicht aus dem Namen der Kulturart ableiten.
farbe_as <- function(nr, namen) {
  name <- unname(namen[nr])
  if (length(name) == 0 || is.na(name)) return(farben_gruppen[["Sonstige"]])
  if (grepl("acker|obst|reb|gartenbau", name, ignore.case = TRUE)) return(farben_gruppen[["Ackerland"]])
  if (grepl("wies|weid|grünland", name, ignore.case = TRUE)) return(farben_gruppen[["Dauergruenland"]])
  farben_gruppen[["Sonstige"]]}

# BLW-Kulturartnummer -> Nutzungsgruppe mit dem neuen Attribut Erscheinung.
blw_gruppe <- blw_lang |>
  filter(!is.na(blw_nr)) |>
  distinct(blw_nr, nutzungsgruppe) |>
  group_by(blw_nr) |>
  summarise(nutzungsgruppe = first(nutzungsgruppe), .groups = "drop") |>
  tibble::deframe()

farbe_einer_klasse <- function(x) {
  if (x %in% names(farben_gruppen)) return(unname(farben_gruppen[x]))
  if (startsWith(x, "BLW_")) {
    nr <- sub("^BLW_", "", x)
    gruppe <- unname(blw_gruppe[nr])
    if (length(gruppe) == 0 || is.na(gruppe)) gruppe <- "Sonstige"
    return(unname(farben_gruppen[gruppe]))}
  if (startsWith(x, "AS18_72_")) return(farbe_as(sub("^AS18_72_", "", x), namen_as72))
  if (startsWith(x, "AS18_17_")) return(farbe_as(sub("^AS18_17_", "", x), namen_as17))
  unname(farben_gruppen[["Sonstige"]])}

klassen <- unique(plot_daten$farbklasse)
farben <- setNames(vapply(klassen, farbe_einer_klasse, character(1)), klassen)

legenden_label <- function(x) {
  if (startsWith(x, "BLW_")) {
    nr <- sub("^BLW_", "", x)
    name <- unname(namen_blw[nr])
    if (length(name) && !is.na(name)) return(paste0("BLW ", nr, ": ", name))}
  if (startsWith(x, "AS18_72_")) {
    nr <- sub("^AS18_72_", "", x)
    name <- unname(namen_as72[nr])
    if (length(name) && !is.na(name)) return(paste0("AS18_72 ", nr, ": ", name))}
  if (startsWith(x, "AS18_17_")) {
    nr <- sub("^AS18_17_", "", x)
    name <- unname(namen_as17[nr])
    if (length(name) && !is.na(name)) return(paste0("AS18_17 ", nr, ": ", name))}
  if (x == "Dauergruenland") return("Grasland (ohne Kunstwiesen)")
  x}

# 6. Grafik -------------------------------------------------------------------
diagramm <- ggplot(plot_daten, aes(x = jahr, y = y, fill = farbklasse)) +
  geom_tile(width = 0.98, height = 0.85, colour = "white", linewidth = 0.2) +
  geom_text(aes(label = beschriftung), size = 2.4, colour = "black") +
  scale_x_continuous(breaks = jahre, limits = c(min(jahre) - 0.5, max(jahre) + 0.5), expand = c(0, 0)) +
  scale_y_reverse(
    breaks = (seq_len(nrow(punkte)) - 1) * 4 + 2,
    labels = punkte$RELI,
    expand = expansion(add = 0.6)) +
  scale_fill_manual(
    name = "Nutzungsklassen",
    values = farben,
    breaks = names(farben),
    labels = vapply(names(farben), legenden_label, character(1)),
    guide = guide_legend(ncol = 1)) +
  labs(
    title = "Arealstatistik (AS18) und Kulturflächen 2017–2025",
    subtitle = "Je Punkt (oben nach unten): AS18_72, AS18_17 und BLW-Kulturart",
    caption = "AS18 bleibt in allen Jahren dieselbe Referenzklassifikation; nur BLW ist eine jährliche Zeitreihe.",
    x = "Jahr", y = "RELI-Punktnummer") +
  theme_minimal() +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "right",
    legend.title = element_text(face = "bold"),
    legend.text = element_text(size = 8))

print(diagramm)

# Grafik speichern

# Anzahl der dargestellten RELI-Punkte bestimmen
anzahl_punkte <- nrow(punkte)

# Pro Punkt 0.35 Zoll Bildhöhe vorsehen
# Zusätzlich 3 Zoll für Titel, Achsen und Legende
bildhoehe <- anzahl_punkte * 1.5 + 3

# Diagramm exportieren
ggsave(
  filename = here::here("Visualisierungen", "FF-AG-1a.png"),
  plot = diagramm,
  width = 26,
  height = bildhoehe,
  units = "cm",
  dpi = 300,
  limitsize = FALSE,
  bg = "white")


