# Einführungsjahr der Kulturflächen pro Gemeinde (Kanton Zürich):
# Erstes Datenjahr, in dem die Gemeinde mindestens `mindestanteil` ihrer maximalen
# jährlichen Flächenzahl erreicht. Einzelne frühe Flächen zählen so nicht als
# Einführung (z. B. Bülach 2017: 1 von 877 Flächen).
#
# Die aggregierten Flächen enthalten keine Gemeindenummer. Sie werden deshalb über
# einen Punkt innerhalb der Fläche räumlich der heutigen Gemeinde zugeordnet.
# Voraussetzung: Kulturflächen_aggregieren.R wurde ausgeführt.

library(sf)
library(ggplot2)

pfad_flaechen <- here::here("data", "Kulturflaechen_aggregiert.gpkg")
pfad_grenzen <- here::here("data", "swissBOUNDARIES3D_1_5_LV95_LN02.gpkg")
pfad_plot_stufen <- here::here("Visualisierungen", "03_Neue_Flaechen_pro_Gemeinde_und_Jahr.png")
pfad_tabelle_stufen <- here::here("Dokumentation", "Neue_Flaechen_pro_Gemeinde_und_Jahr.csv")
mindestanteil <- 0.5  # 0 = schon eine einzige Fläche gilt als Einführung
speichern <- TRUE  # TRUE = Heatmap zusätzlich als PNG speichern

# Einlesen ------------------------------------------------------------------------
flaechen <- st_read(pfad_flaechen, quiet = TRUE)
gemeinden <- st_read(
  pfad_grenzen,
  query = paste(
    "SELECT bfs_nummer AS bfs, name, geom FROM tlm_hoheitsgebiet",
    "WHERE kantonsnummer = 1 AND objektart = 'Gemeindegebiet'"
  ),
  quiet = TRUE
)
gemeinden <- st_zm(gemeinden)

# Flächen den Gemeinden zuordnen -----------------------------------------------------
punkte <- st_point_on_surface(st_geometry(flaechen))
treffer <- st_intersects(punkte, gemeinden)
stopifnot(all(lengths(treffer) <= 1))
ohne_gemeinde <- lengths(treffer) == 0
cat(sprintf("Ohne Gemeinde ausgeschlossen: %d von %d Flächen\n", sum(ohne_gemeinde), length(treffer)))

bfs <- rep(NA_integer_, length(treffer))
bfs[!ohne_gemeinde] <- gemeinden$bfs[unlist(treffer)]

# Einführungsjahr ---------------------------------------------------------------------
# st_read setzt Spaltennamen, die mit einer Ziffer beginnen, ein "X" voran.
spalten <- grep("^X?[0-9]{4}_blw_nr$", names(flaechen), value = TRUE)
stopifnot(length(spalten) > 0)
jahre <- as.integer(gsub("[^0-9]", "", spalten))

# Anzahl Flächen pro Gemeinde (Zeile) und Jahr (Spalte)
anzahl <- sapply(spalten, function(s) tapply(!is.na(flaechen[[s]]), bfs, sum))
colnames(anzahl) <- jahre

maximum <- apply(anzahl, 1, max)
position <- apply(anzahl > 0 & anzahl >= mindestanteil * maximum, 1, which.max)
einfuehrung <- data.frame(
  bfs = as.integer(rownames(anzahl)),
  einfuehrungsjahr = jahre[position],
  flaechen_im_einfuehrungsjahr = anzahl[cbind(seq_len(nrow(anzahl)), position)],
  flaechen_maximum = maximum
)

namen <- unique(st_drop_geometry(gemeinden)[c("bfs", "name")])
tabelle <- merge(namen, einfuehrung, by = "bfs", all.x = TRUE)
tabelle <- tabelle[order(tabelle$einfuehrungsjahr, tabelle$name), ]
print(tabelle, row.names = FALSE)
print(table(tabelle$einfuehrungsjahr, useNA = "ifany"))

# Stufenweise Einführung -----------------------------------------------------------------
# Eine gis_nr gilt in dem Jahr als neu, in dem sie zum ersten Mal vorkommt.
erfasst <- !is.na(as.matrix(st_drop_geometry(flaechen)[spalten]))
erstes_jahr <- jahre[max.col(erfasst, ties.method = "first")]

neu <- table(bfs = bfs, jahr = factor(erstes_jahr, levels = sort(jahre)))
neu <- unclass(neu)
stopifnot(sum(neu) == sum(!ohne_gemeinde))

total <- rowSums(neu)

stufen <- data.frame(bfs = as.integer(rownames(neu)))
stufen$name <- namen$name[match(stufen$bfs, namen$bfs)]
stufen <- cbind(stufen, as.data.frame.matrix(neu, optional = TRUE))
stufen$total <- total
# Anteil des grössten Jahres: nahe 100 % = auf einmal, tief = eher stufenweise
stufen$anteil_groesstes_jahr <- round(apply(neu, 1, max) / total, 3)
# Jahr mit den meisten neuen Flächen (bei Gleichstand das frühere)
stufen$jahr_meiste_flaechen <- as.integer(colnames(neu))[max.col(neu, ties.method = "first")]
stufen <- stufen[order(stufen$jahr_meiste_flaechen, -stufen$anteil_groesstes_jahr, stufen$name), ]
print(summary(stufen$anteil_groesstes_jahr))
write.csv2(stufen, pfad_tabelle_stufen, row.names = FALSE, fileEncoding = "UTF-8")

# Heatmap: Anteil der neuen Flächen pro Jahr. Gemeinden nach dem Jahr mit den meisten
# neuen Flächen sortiert (früheste oben), innerhalb des Jahres nach Höhe des Anteils.
reihenfolge <- rev(stufen$name)
lang <- data.frame(
  name = factor(namen$name[match(as.integer(rownames(neu)), namen$bfs)], levels = reihenfolge),
  jahr = rep(as.integer(colnames(neu)), each = nrow(neu)),
  anzahl = as.vector(neu),
  anteil = as.vector(neu / total)
)
lang$anteil[lang$anzahl == 0] <- NA

p_stufen <- ggplot(lang, aes(jahr, name, fill = anteil)) +
  geom_tile(colour = "white", linewidth = 0.4) +
  scale_x_continuous(breaks = sort(jahre), position = "top", expand = c(0, 0)) +
  scale_fill_gradient(
    low = "#cde2fb", high = "#0d366b", na.value = "grey95",
    labels = function(x) paste0(round(x * 100), " %"),
    name = "Anteil an allen Flächen
der Gemeinde"
  ) +
  labs(
    title = "Neu erfasste Flächen (gis_nr) pro Gemeinde und Jahr",
    subtitle = "Kanton Zürich. Sortiert nach dem Jahr mit den meisten neuen Flächen. Grau = keine neuen Flächen.",
    x = NULL, y = NULL
  ) +
  theme_minimal(base_size = 9) +
  theme(
    panel.grid = element_blank(),
    legend.position = "top",
    legend.justification = "left",
    plot.title.position = "plot",
    axis.text.y = element_text(size = 6.5)
  )

print(p_stufen)
if (speichern) ggsave(pfad_plot_stufen, p_stufen, width = 18, height = 42, units = "cm", dpi = 200, bg = "white")
