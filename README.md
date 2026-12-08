# Daten
# Sktipte
# Visualisierungen

# GitHub Page
`quarto render` im Projektordner rendert alle Notebooks in `Analyse/` nach `html_githubpage/` (nicht im Repo, Konfiguration in `_quarto.yml`). Von dort kopiert das Repo [bericht](https://github.com/5230-VP-GIS/bericht) sie auf die Projekt-Website, siehe README dort.

Achtung: Die Notebooks schreiben beim Rendern auch Zwischenergebnisse (z. B. `data/`, `Analyse/Uebergangsmatrizen/`, `Analyse/06_Markov_Funktionen.R`).
