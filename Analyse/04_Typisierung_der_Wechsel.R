# Wechsel der Agrarnutzung pro Arealstatistik-Punkt typisieren (Kanton Zürich).
#
# Eingabe: data/Arealstatistik_Kulturflaechen.gpkg (aus Skript 02). Verwendet werden nur
# Punkte, die in mindestens einem Jahr in einer Kulturfläche lagen.
#
# Drei Ebenen werden unterschieden:
#   - Kultur:          blw_nr (z. B. Winterweizen -> Silomais)
#   - Erscheinung:     Acker, Kunstwiese, Grasland, Dauerkultur, Wald, ...
#   - Hauptkategorie:  inventarnahe Zusammenfassung der Erscheinung:
#                        Ackerland     = Acker, Brache/Streifen, Kunstwiese (Fruchtfolge = ja)
#                        Dauergrünland = Grasland, Streue
#                        Dauerkultur   = Dauerkultur, geschützter Anbau
#                        Übrige        = Wald, Gehölz, Gewässer, Gebäude, Garten, Strukturen
#                        Unbestimmt    = "Nutzung bestimmen" u. ä. (wird wie ein fehlendes Jahr
#                                        behandelt und separat markiert)
#
# Ein Wechsel ist eine Änderung zwischen zwei aufeinanderfolgenden *beobachteten* Jahren.
# Jahre ohne Fläche (NA) werden übersprungen; der Wert davor wird weitergetragen.
#
# Ergebnis pro Punkt (data/Typisierung_Wechsel.gpkg):
#   anz_jahre_beobachtet, wechsel_{kultur,erscheinung,haupt}, wechselrate_{...},
#   haupt_erster/haupt_letzter, erstes_jahr/letztes_jahr, laengste_phase_haupt,
#   umbrueche (Dauergrünland -> Ackerland), ansaaten (Ackerland -> Dauergrünland),
#   jahre_dg_vor_umbruch (+ _zensiert), trajektorie, trajektorie_detail,
#   eintritt/austritt, Hinweise auf mögliche Artefakte (hinweis_*), haupt_{jahr}.
#
# Zusätzlich Tabellen (data/Typisierung_*.csv) und Grafiken (Visualisierungen/04-06_*.png).

library(sf)
library(ggplot2)

pfad_eingabe <- here::here("data", "Arealstatistik_Kulturflaechen.gpkg")
pfad_klassen <- here::here("Analyse", "Klassifikation_Nutzungskategorien.csv")
pfad_ausgabe <- here::here("data", "Typisierung_Wechsel.gpkg")
pfad_tabelle <- function(name) here::here("data", paste0("Typisierung_", name, ".csv"))
pfad_grafik <- function(name) here::here("Visualisierungen", paste0(name, ".png"))

print("script running...")

# Daten einlesen ------------------------------------------------------------------------
punkte <- st_read(pfad_eingabe, quiet = TRUE)
punkte <- punkte[punkte$mind_einmal_kulturflaeche, ]
attr <- st_drop_geometry(punkte)
cat(sprintf("%d Punkte mit mindestens einem Jahr in einer Kulturfläche\n", nrow(punkte)))

# Jahre aus den Spaltennamen ableiten (st_read setzt ein "X" vor Namen mit Ziffer)
jahre <- sort(as.integer(sub("^X?([0-9]{4})_blw_nr$", "\\1",
                             grep("^X?[0-9]{4}_blw_nr$", names(attr), value = TRUE))))
stopifnot(length(jahre) > 1, all(diff(jahre) == 1))

# Matrix Punkte x Jahre für ein Attribut
spalten <- function(a) {
  namen <- vapply(jahre, function(j) grep(sprintf("^X?%d_%s$", j, a), names(attr), value = TRUE),
                  character(1))
  m <- as.matrix(as.data.frame(lapply(attr[namen], as.character)))
  dimnames(m) <- list(NULL, jahre)
  m
}
kultur <- spalten("blw_nr")
erscheinung <- spalten("Erscheinung")
gis_nr <- spalten("gis_nr")

klassen <- read.csv2(pfad_klassen, fileEncoding = "UTF-8-BOM", colClasses = "character")
codes_ausserhalb_katalog <- as.integer(klassen$blw_nr[klassen$im_blw_katalog_2025 == "nein"])

# Hauptkategorie ----------------------------------------------------------------------
haupt_von_erscheinung <- c(
  "Acker" = "Ackerland",
  "Acker (Brache/Streifen)" = "Ackerland",
  "Grasland (Kunstwiese)" = "Ackerland",
  "Grasland" = "Dauergrünland",
  "Grasland (Streue)" = "Dauergrünland",
  "Dauerkultur" = "Dauerkultur",
  "Geschützter Anbau (festes Fundament)" = "Dauerkultur",
  "Geschützter Anbau (ohne Fundament)" = "Dauerkultur",
  "Wald" = "Übrige",
  "Gehölz (Hecke)" = "Übrige",
  "Gewässer" = "Übrige",
  "Gebäude" = "Übrige",
  "Garten (Siedlung)" = "Übrige",
  "Sonstige Struktur" = "Übrige",
  "unbestimmt" = "Unbestimmt"
)
fehlend <- setdiff(unique(erscheinung[!is.na(erscheinung)]), names(haupt_von_erscheinung))
if (length(fehlend) > 0) stop("Erscheinung ohne Hauptkategorie: ", paste(fehlend, collapse = ", "))
stopifnot(!any(!is.na(kultur) & is.na(erscheinung)))

haupt_roh <- matrix(unname(haupt_von_erscheinung[erscheinung]), nrow = nrow(erscheinung),
                    dimnames = dimnames(erscheinung))

# Unbestimmte Jahre für die Wechselzählung auf allen Ebenen wie fehlende Jahre behandeln
unbestimmt <- !is.na(haupt_roh) & haupt_roh == "Unbestimmt"
haupt <- haupt_roh
haupt[unbestimmt] <- NA
kultur_w <- kultur
kultur_w[unbestimmt] <- NA
erscheinung_w <- erscheinung
erscheinung_w[unbestimmt] <- NA

# Hilfsfunktionen (spaltenweise über die Jahre, vektorisiert über alle Punkte) -------------

# Anzahl Wechsel zwischen aufeinanderfolgenden beobachteten Jahren
wechsel_zaehlen <- function(m) {
  letzter <- m[, 1]
  n <- integer(nrow(m))
  for (j in seq_len(ncol(m))[-1]) {
    x <- m[, j]
    n <- n + (!is.na(x) & !is.na(letzter) & x != letzter)
    letzter <- ifelse(is.na(x), letzter, x)
  }
  n
}

# Erster bzw. letzter beobachteter Wert
erster_wert <- function(m) {
  e <- rep(NA_character_, nrow(m))
  for (j in rev(seq_len(ncol(m)))) e <- ifelse(is.na(m[, j]), e, m[, j])
  e
}
letzter_wert <- function(m) {
  e <- rep(NA_character_, nrow(m))
  for (j in seq_len(ncol(m))) e <- ifelse(is.na(m[, j]), e, m[, j])
  e
}

# Längste Folge direkt aufeinanderfolgender Jahre mit demselben Wert (NA unterbricht)
laengste_phase <- function(m) {
  lauf <- as.integer(!is.na(m[, 1]))
  best <- lauf
  for (j in seq_len(ncol(m))[-1]) {
    gleich <- !is.na(m[, j]) & !is.na(m[, j - 1]) & m[, j] == m[, j - 1]
    lauf <- ifelse(gleich, lauf + 1L, as.integer(!is.na(m[, j])))
    best <- pmax(best, lauf)
  }
  best
}

# Übergänge zwischen aufeinanderfolgenden beobachteten Jahren (inkl. gleich -> gleich)
uebergaenge <- function(m, stufen) {
  letzter <- m[, 1]
  von <- character(0)
  nach <- character(0)
  for (j in seq_len(ncol(m))[-1]) {
    x <- m[, j]
    ok <- !is.na(x) & !is.na(letzter)
    von <- c(von, letzter[ok])
    nach <- c(nach, x[ok])
    letzter <- ifelse(is.na(x), letzter, x)
  }
  table(von = factor(von, stufen), nach = factor(nach, stufen))
}

# Kennzahlen pro Punkt ----------------------------------------------------------------
ergebnis <- data.frame(RELI = attr$RELI, GMDE_ID = attr$GMDE_ID, AS_27 = attr$AS_27,
                       AS_72 = attr$AS_72)

beobachtet <- !is.na(kultur)
ergebnis$anz_jahre_beobachtet <- rowSums(beobachtet)
ergebnis$anz_jahre_unbestimmt <- rowSums(unbestimmt)
ergebnis$erstes_jahr <- jahre[max.col(beobachtet, ties.method = "first")]
ergebnis$letztes_jahr <- jahre[max.col(beobachtet, ties.method = "last")]

n_bestimmt <- rowSums(!is.na(haupt))
paare <- ifelse(n_bestimmt > 1, n_bestimmt - 1, NA)
for (ebene in c("kultur", "erscheinung", "haupt")) {
  m <- switch(ebene, kultur = kultur_w, erscheinung = erscheinung_w, haupt = haupt)
  ergebnis[[paste0("wechsel_", ebene)]] <- wechsel_zaehlen(m)
  ergebnis[[paste0("wechselrate_", ebene)]] <- round(ergebnis[[paste0("wechsel_", ebene)]] / paare, 3)
}

ergebnis$haupt_erster <- erster_wert(haupt)
ergebnis$haupt_letzter <- letzter_wert(haupt)
ergebnis$laengste_phase_haupt <- laengste_phase(haupt)

# Umbrüche / Ansaaten und Dauer des Grünlands vor dem ersten Umbruch ----------------------
# Die Dauer zählt beobachtete Dauergrünland-Jahre seit dem letzten anderen Wert. Begann die
# Grünlandphase im ersten beobachteten Jahr, ist die wahre Dauer länger (zensiert = TRUE).
umbrueche <- integer(nrow(haupt))
ansaaten <- integer(nrow(haupt))
kunstwiese_zu_dg <- logical(nrow(haupt))
dg_vor_umbruch <- rep(NA_integer_, nrow(haupt))
dg_zensiert <- rep(NA, nrow(haupt))

letzter <- haupt[, 1]
letzte_erscheinung <- erscheinung_w[, 1]
dg_lauf <- as.integer(!is.na(letzter) & letzter == "Dauergrünland")
dg_ab_beginn <- dg_lauf == 1L
for (j in seq_len(ncol(haupt))[-1]) {
  x <- haupt[, j]
  ok <- !is.na(x) & !is.na(letzter)
  umbruch <- ok & letzter == "Dauergrünland" & x == "Ackerland"
  ansaat <- ok & letzter == "Ackerland" & x == "Dauergrünland"
  erster_umbruch <- umbruch & is.na(dg_vor_umbruch)
  dg_vor_umbruch[erster_umbruch] <- dg_lauf[erster_umbruch]
  dg_zensiert[erster_umbruch] <- dg_ab_beginn[erster_umbruch]
  umbrueche <- umbrueche + umbruch
  ansaaten <- ansaaten + ansaat
  kunstwiese_zu_dg <- kunstwiese_zu_dg |
    (ansaat & !is.na(letzte_erscheinung) & letzte_erscheinung == "Grasland (Kunstwiese)")

  ist_dg <- !is.na(x) & x == "Dauergrünland"
  neu <- ist_dg & !(!is.na(letzter) & letzter == "Dauergrünland")
  dg_ab_beginn[neu] <- is.na(letzter[neu])
  dg_lauf <- ifelse(ist_dg, ifelse(neu, 1L, dg_lauf + 1L), ifelse(is.na(x), dg_lauf, 0L))

  letzter <- ifelse(is.na(x), letzter, x)
  letzte_erscheinung <- ifelse(is.na(erscheinung_w[, j]), letzte_erscheinung, erscheinung_w[, j])
}
ergebnis$umbrueche <- umbrueche
ergebnis$ansaaten <- ansaaten
ergebnis$jahre_dg_vor_umbruch <- dg_vor_umbruch
ergebnis$jahre_dg_vor_umbruch_zensiert <- dg_zensiert

# Trajektorientyp ---------------------------------------------------------------------
w_h <- ergebnis$wechsel_haupt
ergebnis$trajektorie <- with(ergebnis, ifelse(
  n_bestimmt < 2, "Nur ein Jahr bestimmt",
  ifelse(w_h == 0 & wechsel_kultur == 0, "Stabil",
  ifelse(w_h == 0 & haupt_erster == "Ackerland", "Fruchtfolge-Rotation",
  ifelse(w_h == 0, "Wechsel innerhalb Kategorie",
  ifelse(w_h == 1, "Einmaliger Wechsel",
  ifelse(haupt_erster == haupt_letzter, "Rückkehr", "Mehrfacher Wechsel")))))))
ergebnis$trajektorie_detail <- with(ergebnis, ifelse(
  trajektorie %in% c("Einmaliger Wechsel", "Rückkehr", "Mehrfacher Wechsel"),
  paste0(trajektorie, ": ", haupt_erster, " → ", haupt_letzter),
  ifelse(trajektorie == "Nur ein Jahr bestimmt", trajektorie,
         paste0(trajektorie, ": ", haupt_erster))))
ergebnis$acker_gruenland_wechsel <- umbrueche + ansaaten > 0

# Eintritt / Austritt -------------------------------------------------------------------
# Die Erfassung wurde schrittweise eingeführt (2017 ist nur ein kleiner Teil erfasst).
# Erfassungsbeginn einer Gemeinde = erstes Jahr, in dem mindestens die Hälfte ihrer maximalen
# Anzahl erfasster Punkte erreicht ist. Beginnt die Zeitreihe eines Punktes spätestens dann,
# liegt der späte Beginn sehr wahrscheinlich an der Erfassung und nicht an der Nutzung.
gemeinde_start <- sapply(split(as.data.frame(beobachtet), ergebnis$GMDE_ID), function(g) {
  n <- colSums(g)
  jahre[which(n >= 0.5 * max(n))[1]]
})
start_gemeinde <- gemeinde_start[as.character(ergebnis$GMDE_ID)]
ergebnis$eintritt <- ifelse(
  ergebnis$erstes_jahr == min(jahre), paste0("ab ", min(jahre)),
  ifelse(ergebnis$erstes_jahr <= start_gemeinde, "Erfassungsbeginn Gemeinde", "Später Eintritt"))
cat("\nErfassungsbeginn der Gemeinden:\n")
print(table(gemeinde_start))
ergebnis$austritt <- ifelse(ergebnis$letztes_jahr == max(jahre), paste0("bis ", max(jahre)),
                            "Früher Austritt")

# Hinweise auf mögliche Artefakte ----------------------------------------------------------
# Hinweise sind keine Urteile: Sie markieren Wechsel, die vor einer Interpretation als echte
# Nutzungsänderung geprüft werden sollten (Kapitel 07 Plausibilisierung).

# Lücke: ein Jahr ohne Fläche zwischen zwei Jahren mit Fläche
erster_idx <- max.col(beobachtet, ties.method = "first")
letzter_idx <- max.col(beobachtet, ties.method = "last")
ergebnis$hinweis_luecke <- (letzter_idx - erster_idx + 1) > ergebnis$anz_jahre_beobachtet

ergebnis$hinweis_unbestimmt <- ergebnis$anz_jahre_unbestimmt > 0

# Code, der im BLW-Katalog 2025 nicht mehr existiert (Katalogänderung statt Nutzungsänderung)
ergebnis$hinweis_code_ausserhalb_katalog <-
  rowSums(matrix(as.integer(kultur) %in% codes_ausserhalb_katalog, nrow = nrow(kultur))) > 0

# Einjähriger Ausreisser: Hauptkategorie A -> B -> A, B genau ein Jahr (kann auch eine
# Grünlanderneuerung sein, oft aber eine verschobene Flächengrenze)
ausreisser <- logical(nrow(haupt))
for (j in 2:(ncol(haupt) - 1)) {
  ausreisser <- ausreisser | (!is.na(haupt[, j - 1]) & !is.na(haupt[, j]) & !is.na(haupt[, j + 1]) &
                                haupt[, j - 1] == haupt[, j + 1] & haupt[, j] != haupt[, j - 1])
}
ergebnis$hinweis_einjaehriger_ausreisser <- ausreisser

# Kunstwiese wird zu Dauergrünland: oft nur eine administrative Umteilung älterer Kunstwiesen
ergebnis$hinweis_kunstwiese_zu_dg <- kunstwiese_zu_dg

# Anteil der Wechsel der Hauptkategorie, bei denen der Punkt gleichzeitig in einer anderen
# Fläche (gis_nr) liegt
wechsel_neue_flaeche <- integer(nrow(haupt))
for (j in seq_len(ncol(haupt))[-1]) {
  wechsel_neue_flaeche <- wechsel_neue_flaeche +
    (!is.na(haupt[, j - 1]) & !is.na(haupt[, j]) & haupt[, j] != haupt[, j - 1] &
       gis_nr[, j] != gis_nr[, j - 1])
}
ergebnis$wechsel_haupt_mit_neuer_gis_nr <- wechsel_neue_flaeche

hinweis_spalten <- grep("^hinweis_", names(ergebnis), value = TRUE)
ergebnis$anz_hinweise <- rowSums(ergebnis[hinweis_spalten])

# Hauptkategorie pro Jahr anhängen (für Karten in QGIS); Jahre ohne Fläche = "Keine Fläche"
for (j in seq_along(jahre)) {
  ergebnis[[paste0("haupt_", jahre[j])]] <- ifelse(is.na(haupt_roh[, j]), "Keine Fläche",
                                                   haupt_roh[, j])
}

# Speichern -----------------------------------------------------------------------------
ausgabe <- st_sf(ergebnis, geometry = st_geometry(punkte))
st_write(ausgabe, pfad_ausgabe, delete_dsn = TRUE, quiet = TRUE)
cat(sprintf("Gespeichert: %s\n", pfad_ausgabe))

# Zusammenfassende Tabellen ----------------------------------------------------------------
anteil <- function(x) round(100 * x / sum(x), 1)
haeufigkeit <- function(x, name) {
  t <- sort(table(x), decreasing = TRUE)
  setNames(data.frame(names(t), as.integer(t), anteil(as.integer(t))),
           c(name, "punkte", "anteil_prozent"))
}

typen <- haeufigkeit(ergebnis$trajektorie, "trajektorie")
typen_detail <- haeufigkeit(ergebnis$trajektorie_detail, "trajektorie_detail")
cat("\nTrajektorientypen:\n")
print(typen, row.names = FALSE)
cat("\nTrajektorientypen im Detail:\n")
print(typen_detail, row.names = FALSE)

# Zusammenfassung der Wechsel pro Ebene
ebenen <- do.call(rbind, lapply(c("kultur", "erscheinung", "haupt"), function(e) {
  w <- ergebnis[[paste0("wechsel_", e)]][n_bestimmt > 1]
  data.frame(ebene = e, punkte = length(w), ohne_wechsel = sum(w == 0),
             mit_wechsel = sum(w > 0), anteil_mit_wechsel = round(100 * mean(w > 0), 1),
             mittel_wechsel = round(mean(w), 2))
}))
cat("\nWechsel pro Ebene (Punkte mit mind. zwei bestimmten Jahren):\n")
print(ebenen, row.names = FALSE)

stufen_haupt <- c("Ackerland", "Dauergrünland", "Dauerkultur", "Übrige")
stufen_erscheinung <- setdiff(names(haupt_von_erscheinung), "unbestimmt")
matrix_haupt <- uebergaenge(haupt, stufen_haupt)
matrix_erscheinung <- uebergaenge(erscheinung_w, stufen_erscheinung)
cat("\nÜbergänge Hauptkategorie (Jahr t -> nächstes beobachtetes Jahr):\n")
print(matrix_haupt)

# Wechsel der Hauptkategorie pro Jahr (Jahr = Jahr nach dem Wechsel)
pro_jahr <- do.call(rbind, lapply(seq_along(jahre)[-1], function(j) {
  von <- haupt[, j - 1]
  nach <- haupt[, j]
  ok <- !is.na(von) & !is.na(nach) & von != nach
  if (!any(ok)) return(NULL)
  t <- table(paste(von[ok], "→", nach[ok]))
  data.frame(jahr = jahre[j], uebergang = names(t), punkte = as.integer(t))
}))

hinweise <- data.frame(
  hinweis = c(hinweis_spalten, "mind. ein Hinweis"),
  alle_punkte = c(colSums(ergebnis[hinweis_spalten]), sum(ergebnis$anz_hinweise > 0)),
  punkte_mit_haupt_wechsel = c(colSums(ergebnis[w_h > 0, hinweis_spalten]),
                               sum(ergebnis$anz_hinweise[w_h > 0] > 0)))
cat("\nHinweise auf mögliche Artefakte:\n")
print(hinweise, row.names = FALSE)

ein_austritt <- as.data.frame(table(eintritt = ergebnis$eintritt, austritt = ergebnis$austritt))
cat("\nEintritt und Austritt der Zeitreihen:\n")
print(ein_austritt, row.names = FALSE)

umbruch_dauer <- with(ergebnis[!is.na(ergebnis$jahre_dg_vor_umbruch), ],
                      as.data.frame(table(jahre_dg_vor_umbruch = jahre_dg_vor_umbruch,
                                          zensiert = jahre_dg_vor_umbruch_zensiert)))

typ_as27 <- as.data.frame.matrix(table(AS_27 = ergebnis$AS_27, ergebnis$trajektorie))
typ_as27 <- cbind(AS_27 = rownames(typ_as27), typ_as27)

gemeinden <- do.call(rbind, lapply(split(ergebnis, ergebnis$GMDE_ID), function(g) {
  data.frame(GMDE_ID = g$GMDE_ID[1], punkte = nrow(g),
             mit_haupt_wechsel = sum(g$wechsel_haupt > 0),
             acker_gruenland_wechsel = sum(g$acker_gruenland_wechsel),
             anteil_acker_gruenland = round(100 * mean(g$acker_gruenland_wechsel), 1),
             mittel_wechsel_kultur = round(mean(g$wechsel_kultur), 2))
}))

tabellen <- list(
  Trajektorien = typen, Trajektorien_Detail = typen_detail, Ebenen = ebenen,
  Uebergaenge_Hauptkategorie = as.data.frame(matrix_haupt),
  Uebergaenge_Erscheinung = as.data.frame(matrix_erscheinung),
  Wechsel_pro_Jahr = pro_jahr, Hinweise = hinweise, Eintritt_Austritt = ein_austritt, Dauer_vor_Umbruch = umbruch_dauer,
  Trajektorie_AS27 = typ_as27, Gemeinden = gemeinden
)
for (n in names(tabellen)) {
  write.csv2(tabellen[[n]], pfad_tabelle(n), row.names = FALSE, fileEncoding = "UTF-8")
}
cat(sprintf("Tabellen gespeichert: %s\n", pfad_tabelle("*")))

# Grafiken ------------------------------------------------------------------------------
# Kategorienfarben (geprüft auf Farbfehlsichtigkeit; Beschriftungen tragen die Identität mit)
farben_haupt <- c(
  "Ackerland" = "#eda100",
  "Dauergrünland" = "#008300",
  "Dauerkultur" = "#e87ba4",
  "Übrige" = "#2a78d6",
  "Unbestimmt" = "#b5b3ab",
  "Keine Fläche" = "#deddd8"
)
thema <- theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), plot.title = element_text(face = "bold"),
        plot.title.position = "plot", plot.caption = element_text(colour = "grey40"))

# 04: Trajektorientypen
reihenfolge <- c("Stabil", "Fruchtfolge-Rotation", "Wechsel innerhalb Kategorie",
                 "Einmaliger Wechsel", "Rückkehr", "Mehrfacher Wechsel", "Nur ein Jahr bestimmt")
typen$trajektorie <- factor(typen$trajektorie, rev(reihenfolge))
typen$wechsel_haupt <- typen$trajektorie %in% c("Einmaliger Wechsel", "Rückkehr",
                                                 "Mehrfacher Wechsel")
p <- ggplot(typen, aes(x = punkte, y = trajektorie, fill = wechsel_haupt)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = sprintf("%s (%.1f %%)", format(punkte, big.mark = "'"), anteil_prozent)),
            hjust = -0.08, size = 3.4, colour = "grey15") +
  scale_fill_manual(values = c(`FALSE` = "#9ec5f4", `TRUE` = "#2a78d6"),
                    labels = c(`FALSE` = "Hauptkategorie gleich", `TRUE` = "Hauptkategorie wechselt"),
                    name = NULL) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.25)), labels = function(x) format(x, big.mark = "'")) +
  labs(title = "Typen der Nutzungsverläufe 2017–2025",
       subtitle = "Arealstatistik-Punkte mit mindestens einem Jahr in einer Kulturfläche, Kanton Zürich",
       x = "Anzahl Punkte", y = NULL,
       caption = "Hauptkategorie: Ackerland (inkl. Kunstwiese), Dauergrünland, Dauerkultur, Übrige") +
  thema + theme(panel.grid.major.y = element_blank(), legend.position = "top",
                legend.justification = "left")
ggsave(pfad_grafik("04_Trajektorientypen"), p, width = 9, height = 4.8, dpi = 300, bg = "white")

# 05: Übergangsmatrix der Hauptkategorie (nur Wechsel, Diagonale ausgeblendet)
uebergang_heatmap <- function(tab, titel, datei, breite, hoehe) {
  d <- as.data.frame(tab)
  d <- d[as.character(d$von) != as.character(d$nach), ]
  d$Freq[d$Freq == 0] <- NA
  grenze <- exp(mean(log(range(d$Freq, na.rm = TRUE))))
  p <- ggplot(d, aes(x = nach, y = von, fill = Freq)) +
    geom_tile(colour = "white", linewidth = 1) +
    geom_text(aes(label = ifelse(is.na(Freq), "", format(Freq, big.mark = "'")),
                  colour = !is.na(Freq) & Freq > grenze), size = 3.2) +
    scale_colour_manual(values = c(`FALSE` = "grey10", `TRUE` = "white"), guide = "none") +
    scale_fill_gradient(low = "#cde2fb", high = "#104281", trans = "log10", na.value = "grey97",
                        name = "Übergänge", labels = function(x) format(x, big.mark = "'")) +
    scale_y_discrete(limits = rev) +
    labs(title = titel,
         subtitle = "Summe aller Wechsel von einem beobachteten Jahr zum nächsten, 2017–2025",
         x = "nach", y = "von") +
    thema + theme(panel.grid = element_blank(), axis.text.x = element_text(angle = 35, hjust = 1))
  ggsave(pfad_grafik(datei), p, width = breite, height = hoehe, dpi = 300, bg = "white")
}
uebergang_heatmap(matrix_haupt, "Wechsel zwischen Hauptkategorien",
                  "05_Uebergaenge_Hauptkategorie", 7, 5)
uebergang_heatmap(matrix_erscheinung, "Wechsel zwischen Erscheinungen",
                  "05_Uebergaenge_Erscheinung", 11, 8.5)

# 06: Alluvialdiagramm der Punkte mit Wechsel der Hauptkategorie
# Alle Jahre werden gezeigt, damit auch kurzfristige Wechsel (A -> B -> A) sichtbar sind.
# In den ersten Jahren ist erst ein Teil der Punkte erfasst ("Keine Fläche" ist dort gross).
erfasst <- colMeans(beobachtet)
stichjahre <- jahre
cat(sprintf("\nAnteil erfasster Punkte pro Jahr: %s\n",
            paste(sprintf("%d: %.0f %%", jahre, 100 * erfasst), collapse = ", ")))
fluss <- ergebnis[ergebnis$wechsel_haupt > 0, paste0("haupt_", stichjahre)]
# Das Flussdiagramm wird direkt mit ggplot2 gezeichnet (Blöcke = Kategorien pro Stichjahr,
# Bänder = Punkte, die zwischen zwei Stichjahren von einer Kategorie in eine andere gehen).
stufen_fluss <- names(farben_haupt)
fluss <- ergebnis[ergebnis$wechsel_haupt > 0, paste0("haupt_", stichjahre)]
n_fluss <- nrow(fluss)
luecke <- 0.015 * n_fluss  # Abstand zwischen den Blöcken
breite <- 0.12             # halbe Blockbreite

# Blöcke: Unter- und Obergrenze jeder Kategorie pro Stichjahr
bloecke <- do.call(rbind, lapply(seq_along(stichjahre), function(i) {
  n <- as.integer(table(factor(fluss[[i]], stufen_fluss)))
  oben <- cumsum(n) + luecke * (seq_along(n) - 1)
  data.frame(x = i, kategorie = stufen_fluss, n = n, unten = oben - n, oben = oben)
}))
bloecke <- bloecke[bloecke$n > 0, ]

# Bänder zwischen aufeinanderfolgenden Stichjahren
s_kurve <- function(t) (1 - cos(pi * t)) / 2
t <- seq(0, 1, length.out = 40)
baender <- do.call(rbind, lapply(seq_along(stichjahre)[-1], function(i) {
  tab <- table(von = factor(fluss[[i - 1]], stufen_fluss), nach = factor(fluss[[i]], stufen_fluss))
  d <- as.data.frame(tab, stringsAsFactors = FALSE)
  d <- d[d$Freq > 0, ]
  basis_von <- setNames(bloecke$unten[bloecke$x == i - 1], bloecke$kategorie[bloecke$x == i - 1])
  basis_nach <- setNames(bloecke$unten[bloecke$x == i], bloecke$kategorie[bloecke$x == i])
  # Ausgehende Bänder im Block nach Zielkategorie, eingehende nach Herkunft stapeln
  d <- d[order(match(d$von, stufen_fluss), match(d$nach, stufen_fluss)), ]
  d$von_unten <- basis_von[d$von] + ave(d$Freq, d$von, FUN = cumsum) - d$Freq
  d <- d[order(match(d$nach, stufen_fluss), match(d$von, stufen_fluss)), ]
  d$nach_unten <- basis_nach[d$nach] + ave(d$Freq, d$nach, FUN = cumsum) - d$Freq
  do.call(rbind, lapply(seq_len(nrow(d)), function(k) {
    x <- (i - 1 + breite) + t * (1 - 2 * breite)
    u <- d$von_unten[k] + (d$nach_unten[k] - d$von_unten[k]) * s_kurve(t)
    data.frame(band = paste(i, k), kategorie = d$von[k],
               x = c(x, rev(x)), y = c(u, rev(u + d$Freq[k])))
  }))
}))

p <- ggplot() +
  geom_polygon(data = baender, aes(x = x, y = y, group = band, fill = kategorie), alpha = 0.45) +
  geom_rect(data = bloecke, aes(xmin = x - breite, xmax = x + breite, ymin = unten, ymax = oben,
                                fill = kategorie), colour = "white", linewidth = 0.4) +
  geom_text(data = bloecke[bloecke$n > 0.05 * n_fluss, ],
            aes(x = x, y = (unten + oben) / 2, label = format(n, big.mark = "'")),
            size = 2.5, colour = "grey10") +
  scale_fill_manual(values = farben_haupt, breaks = intersect(stufen_fluss, bloecke$kategorie),
                    name = "Hauptkategorie") +
  scale_x_continuous(breaks = seq_along(stichjahre), labels = stichjahre) +
  scale_y_continuous(labels = function(x) format(x, big.mark = "'")) +
  labs(title = "Verläufe der Punkte mit Wechsel der Hauptkategorie",
       subtitle = sprintf("%s Punkte, Zustand pro Jahr; Bänder in der Farbe der Herkunft",
                          format(n_fluss, big.mark = "'")),
       x = NULL, y = "Anzahl Punkte") +
  thema + theme(panel.grid.major.x = element_blank())
ggsave(pfad_grafik("06_Verlaeufe_Hauptkategorie"), p, width = 13, height = 6.5, dpi = 300, bg = "white")

# 07: Wechselmuster pro Punkt (Sequenzdiagramm)
# Eine Zeile pro Punkt mit Wechsel der Hauptkategorie, eine Spalte pro Jahr. Die Punkte sind
# nach Anzahl Wechsel gruppiert und innerhalb der Gruppe nach dem Jahr des ersten Wechsels
# sortiert. So wird sichtbar, ob immer dieselben Punkte wechseln oder jedes Jahr andere.
w_idx <- which(ergebnis$wechsel_haupt > 0)
h <- haupt[w_idx, , drop = FALSE]
erster_wechsel <- rep(NA_integer_, nrow(h))
letzter <- h[, 1]
for (j in seq_len(ncol(h))[-1]) {
  neu <- is.na(erster_wechsel) & !is.na(h[, j]) & !is.na(letzter) & h[, j] != letzter
  erster_wechsel[neu] <- jahre[j]
  letzter <- ifelse(is.na(h[, j]), letzter, h[, j])
}
n_w <- ergebnis$wechsel_haupt[w_idx]
gruppe <- ifelse(n_w >= 3, "3+", as.character(n_w))
gruppen <- sort(unique(gruppe))
gruppe_label <- vapply(gruppen, function(g) {
  ist <- gruppe == g
  sprintf("%s Wechsel\n%s Punkte (%.0f %%)\n%.0f %% aller Wechsel",
          sub("3\\+", paste0("3–", max(n_w)), g),
          format(sum(ist), big.mark = "'"), 100 * mean(ist), 100 * sum(n_w[ist]) / sum(n_w))
}, character(1))

sequenz <- apply(ergebnis[w_idx, paste0("haupt_", jahre)], 1, paste, collapse = "|")
reihenfolge_punkte <- order(gruppe, erster_wechsel, ergebnis$haupt_erster[w_idx], sequenz)
zeile <- integer(length(w_idx))
zeile[reihenfolge_punkte] <- ave(seq_along(reihenfolge_punkte), gruppe[reihenfolge_punkte],
                                 FUN = seq_along)

muster <- do.call(rbind, lapply(seq_along(jahre), function(j) {
  data.frame(jahr = jahre[j], zeile = zeile,
             gruppe = factor(gruppe_label[gruppe], gruppe_label),
             kategorie = ergebnis[[paste0("haupt_", jahre[j])]][w_idx])
}))
muster$kategorie <- factor(muster$kategorie, names(farben_haupt))

p <- ggplot(muster, aes(x = jahr, y = zeile, fill = kategorie)) +
  geom_raster() +
  facet_grid(gruppe ~ ., scales = "free_y", switch = "y") +
  scale_fill_manual(values = farben_haupt, breaks = intersect(names(farben_haupt),
                                                               muster$kategorie),
                    name = "Hauptkategorie") +
  scale_x_continuous(breaks = jahre, expand = c(0, 0)) +
  scale_y_reverse(expand = c(0, 0)) +
  labs(title = "Wechseln immer dieselben Punkte?",
       subtitle = sprintf(paste0("%s Punkte mit Wechsel der Hauptkategorie; eine Zeile pro Punkt, ",
                                 "sortiert nach Jahr des ersten Wechsels"),
                          format(length(w_idx), big.mark = "'")),
       x = NULL, y = NULL,
       caption = "Gruppenhöhe nicht massstäblich: Die Anzahl Punkte steht in der Beschriftung.") +
  thema +
  theme(panel.grid = element_blank(), axis.text.y = element_blank(),
        strip.placement = "outside", strip.text.y.left = element_text(angle = 0, hjust = 1),
        panel.spacing.y = unit(10, "pt"))
ggsave(pfad_grafik("07_Wechselmuster_pro_Punkt"), p, width = 10, height = 7, dpi = 300,
       bg = "white")

cat("Grafiken gespeichert in Visualisierungen/\n")
