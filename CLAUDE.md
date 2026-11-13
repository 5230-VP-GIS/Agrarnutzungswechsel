# Projektanweisungen

## Ablage von Dateien

- **Visualisierungen** (PNG, PDF, SVG usw.) werden im Ordner `Visualisierungen/` gespeichert.
- **R-Skripte** (`.R`) werden im Ordner `Analyse/` abgelegt, auch Skripte, die Grafiken erzeugen.
- R-Skripte werden vom Projektordner aus ausgeführt (RStudio-Projekt `Aggrarnutzungswechsel.Rproj`). Pfade im Skript sind daher relativ zum Projektordner, z. B. `ggsave("Visualisierungen/<name>.png", ...)`.
