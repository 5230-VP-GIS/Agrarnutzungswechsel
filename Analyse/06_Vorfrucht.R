# Vorfrucht-Analyse: Welche Kultur steht am wahrscheinlichsten im Vorjahr einer Kultur?
#
# Eingabe: data/Arealstatistik_Kulturflaechen.gpkg (aus Skript 02).
# Grundlage sind die Arealstatistik-Punkte (Stichprobe, flächenproportional). Für jedes Paar
# direkt aufeinanderfolgender Jahre (t-1, t), in denen ein Punkt in beiden Jahren eine Kultur
# hat, wird der Übergang Vorfrucht -> Kultur gezählt. Jahre mit "Nutzung bestimmen" (0399)
# oder ohne Fläche werden NICHT überbrückt (anders als in Skript 04), damit wirklich das
# Vorjahr betrachtet wird.
#
# P(Vorfrucht = A | Kultur = B) = n(A -> B) / n(* -> B)
#
# Ausgabe:
#   data/Vorfrucht_alle.csv        alle Paare mit Anzahl und Wahrscheinlichkeit
#   data/Vorfrucht_top.csv         pro Kultur die wahrscheinlichste Vorfrucht
#                                  (inkl. und exkl. derselben Kultur)
#   Visualisierungen/08_Vorfrucht_Heatmap.png
#
# Funktion vorfrucht("Silo") gibt die Rangliste für eine bestimmte Kultur aus.

library(sf)
library(ggplot2)

pfad_eingabe <- here::here("data", "Arealstatistik_Kulturflaechen.gpkg")
pfad_klassen <- here::here("Analyse", "Klassifikation_Nutzungskategorien.csv")

min_n <- 30          # Mindestanzahl Übergänge in eine Kultur, damit sie ausgewertet wird
anz_heatmap <- 20    # Anzahl häufigste Kulturen in der Heatmap

# Daten einlesen ------------------------------------------------------------------------
attr <- st_drop_geometry(st_read(pfad_eingabe, quiet = TRUE))
attr <- attr[attr$mind_einmal_kulturflaeche, ]

jahre <- sort(as.integer(sub("^X?([0-9]{4})_blw_nr$", "\\1",
                             grep("^X?[0-9]{4}_blw_nr$", names(attr), value = TRUE))))
namen <- vapply(jahre, function(j) grep(sprintf("^X?%d_blw_nr$", j), names(attr), value = TRUE),
                character(1))
kultur <- sapply(attr[namen], function(x) sprintf("%04d", as.integer(x)))
kultur[kultur == "  NA" | kultur == "NA"] <- NA
kultur[kultur == "0399"] <- NA   # "Nutzung bestimmen" = unbekannt

klassen <- read.csv2(pfad_klassen, fileEncoding = "UTF-8-BOM", colClasses = "character")
name_von <- setNames(klassen$blw_name, klassen$blw_nr)
kname <- function(nr) ifelse(is.na(name_von[nr]), paste0("Code ", nr), name_von[nr])

# Übergänge Vorjahr -> Jahr -------------------------------------------------------------
von <- as.vector(kultur[, -ncol(kultur)])
nach <- as.vector(kultur[, -1])
ok <- !is.na(von) & !is.na(nach)
paare <- as.data.frame(table(vorfrucht_nr = von[ok], kultur_nr = nach[ok]),
                       stringsAsFactors = FALSE)
paare <- paare[paare$Freq > 0, ]
names(paare)[names(paare) == "Freq"] <- "anzahl"

total <- tapply(paare$anzahl, paare$kultur_nr, sum)
paare$total_kultur <- as.integer(total[paare$kultur_nr])
paare$wahrscheinlichkeit <- paare$anzahl / paare$total_kultur
paare$gleiche_kultur <- paare$vorfrucht_nr == paare$kultur_nr
paare$kultur <- kname(paare$kultur_nr)
paare$vorfrucht <- kname(paare$vorfrucht_nr)
paare <- paare[order(-paare$total_kultur, paare$kultur_nr, -paare$anzahl),
               c("kultur_nr", "kultur", "vorfrucht_nr", "vorfrucht", "anzahl",
                 "total_kultur", "wahrscheinlichkeit", "gleiche_kultur")]
rownames(paare) <- NULL

cat(sprintf("%d Übergänge (Jahre %d-%d), %d Kulturen\n",
            sum(ok), min(jahre), max(jahre), length(total)))

# Wahrscheinlichste Vorfrucht pro Kultur -----------------------------------------------
top <- do.call(rbind, lapply(split(paare, paare$kultur_nr), function(g) {
  g <- g[order(-g$anzahl), ]
  a <- g[1, ]
  b <- g[!g$gleiche_kultur, ][1, ]
  anteil_selbst <- sum(g$wahrscheinlichkeit[g$gleiche_kultur])
  data.frame(kultur_nr = a$kultur_nr, kultur = a$kultur, total = a$total_kultur,
             anteil_gleiche_kultur = round(anteil_selbst, 3),
             top_vorfrucht = a$vorfrucht, p_top = round(a$wahrscheinlichkeit, 3),
             top_andere_vorfrucht = b$vorfrucht,
             p_andere = round(b$wahrscheinlichkeit, 3),
             p_andere_bei_wechsel = round(b$anzahl / sum(g$anzahl[!g$gleiche_kultur]), 3))
}))
top <- top[order(-top$total), ]
top$ausreichend_daten <- top$total >= min_n
rownames(top) <- NULL

write.csv2(paare, here::here("data", "Vorfrucht_alle.csv"), row.names = FALSE,
           fileEncoding = "UTF-8")
write.csv2(top, here::here("data", "Vorfrucht_top.csv"), row.names = FALSE,
           fileEncoding = "UTF-8")

kurz <- function(x, n = 40) ifelse(nchar(x) > n, paste0(substr(x, 1, n - 1), "…"), x)
anzeige <- top[top$ausreichend_daten, c("kultur", "total", "anteil_gleiche_kultur",
                                         "top_andere_vorfrucht", "p_andere_bei_wechsel")]
anzeige$kultur <- kurz(anzeige$kultur)
anzeige$top_andere_vorfrucht <- kurz(anzeige$top_andere_vorfrucht)
print(anzeige, row.names = FALSE)

# Abfrage für eine bestimmte Kultur ------------------------------------------------------
vorfrucht <- function(kultur, n = 10, ohne_gleiche = FALSE) {
  treffer <- unique(paare$kultur_nr[paare$kultur_nr == kultur |
                                      grepl(tolower(kultur), tolower(paare$kultur),
                                            fixed = TRUE)])
  if (length(treffer) == 0) stop("Keine Kultur gefunden: ", kultur)
  for (k in treffer) {
    g <- paare[paare$kultur_nr == k, ]
    if (ohne_gleiche) {
      g <- g[!g$gleiche_kultur, ]
      g$wahrscheinlichkeit <- g$anzahl / sum(g$anzahl)
    }
    cat(sprintf("\n%s (%s): %d Übergänge\n", g$kultur[1], k, sum(g$anzahl)))
    print(head(data.frame(vorfrucht = g$vorfrucht, anzahl = g$anzahl,
                          p = round(g$wahrscheinlichkeit, 3)), n), row.names = FALSE)
  }
  invisible(NULL)
}

# Heatmap der häufigsten Kulturen --------------------------------------------------------
haeufig <- head(names(sort(total, decreasing = TRUE)), anz_heatmap)
h <- paare[paare$kultur_nr %in% haeufig & paare$vorfrucht_nr %in% haeufig, ]
stufen <- kname(haeufig)
h$kultur <- factor(h$kultur, stufen)
h$vorfrucht <- factor(h$vorfrucht, rev(stufen))

p <- ggplot(h, aes(kultur, vorfrucht, fill = wahrscheinlichkeit)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = ifelse(wahrscheinlichkeit >= 0.05,
                               sprintf("%.0f", 100 * wahrscheinlichkeit), "")),
            size = 2.6, colour = ifelse(h$wahrscheinlichkeit > 0.5, "white", "grey15")) +
  scale_fill_gradient(low = "#f2f5fa", high = "#1d4e89", labels = scales::percent,
                      name = "P(Vorfrucht | Kultur)") +
  labs(title = "Vorfrucht der häufigsten Kulturen (Kanton Zürich)",
       subtitle = sprintf(paste("Spalte = Kultur im Jahr t, Zeile = Kultur im Jahr t-1;",
                                "Werte in %% pro Spalte (Arealstatistik-Punkte, %d-%d)"),
                          min(jahre), max(jahre)),
       x = "Kultur (Jahr t)", y = "Vorfrucht (Jahr t-1)") +
  theme_minimal(base_size = 10) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), panel.grid = element_blank())

ggsave("Visualisierungen/08_Vorfrucht_Heatmap.png", p, width = 11, height = 9, dpi = 200,
       bg = "white")

# Beispiel
vorfrucht("Zuckerrüben")
vorfrucht("Kunstwiese (ohne Weiden)", ohne_gleiche = TRUE)
