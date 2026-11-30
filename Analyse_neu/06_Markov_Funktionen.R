markov_rueckwaerts <-
function(kulturgruppe, matrix) {
  if (length(kulturgruppe) != 1L || is.na(kulturgruppe) ||
      !kulturgruppe %in% colnames(matrix)) {
    return(NULL)
  }

  p <- as.numeric(matrix[, kulturgruppe])
  if (anyNA(p)) return(NULL)

  data.frame(Kulturgruppe = rownames(matrix), Wahrscheinlichkeit = p) |>
    arrange(desc(Wahrscheinlichkeit))
}
markov_prognose <-
function(kulturgruppe, matrix, top_n = 3L) {
  ergebnis <- markov_rueckwaerts(kulturgruppe, matrix)
  if (is.null(ergebnis)) {
    return(data.frame(
      Rang = NA_integer_, Prognose_Kulturgruppe = NA_character_,
      Wahrscheinlichkeit = NA_real_, Prozent = NA_real_
    ))
  }

  ergebnis |>
    filter(Wahrscheinlichkeit > 0) |>
    slice_head(n = top_n) |>
    transmute(
      Rang = row_number(),
      Prognose_Kulturgruppe = Kulturgruppe,
      Wahrscheinlichkeit,
      Prozent = round(100 * Wahrscheinlichkeit, 2)
    )
}
markov_prognosen_wide <-
function(prognosen, top_n = 3L) {
  prognosen |>
    filter(!is.na(Rang)) |>
    mutate(Rang = factor(Rang, levels = seq_len(top_n))) |>
    pivot_wider(
      id_cols = Kulturgruppe_Folgejahr,
      names_from = Rang,
      names_expand = TRUE,
      values_from = c(Prognose_Kulturgruppe, Wahrscheinlichkeit)
    )
}
markov_unsicherheit <-
function(kulturgruppe, matrix) {
  ergebnis <- markov_rueckwaerts(kulturgruppe, matrix)
  if (is.null(ergebnis)) {
    return(data.frame(Top1 = NA_real_, Top3 = NA_real_, Abstand = NA_real_, Entropie = NA_real_))
  }

  p <- ergebnis$Wahrscheinlichkeit
  p_positiv <- p[p > 0]
  entropie <- -sum(p_positiv * log(p_positiv))
  entropie_norm <- if (length(p) > 1L) entropie / log(length(p)) else 0

  data.frame(
    Top1 = p[1],
    Top3 = sum(head(p, 3L)),
    Abstand = p[1] - if (length(p) >= 2L) p[2] else 0,
    Entropie = max(0, min(1, entropie_norm))
  )
}
zu_nutzungsgruppe <-
function(kulturgruppe) {
  case_when(
    kulturgruppe %in% c("Kunstwiese", "Dauergrünland") ~ kulturgruppe,
    !is.na(kulturgruppe) ~ "Ackerland"
  )
}
markov_nutzungsgruppen <-
function(kulturgruppen, matrix) {
  bind_rows(lapply(kulturgruppen, function(gruppe) {
    verteilung <- markov_rueckwaerts(gruppe, matrix)
    if (is.null(verteilung)) return(NULL)

    verteilung |>
      group_by(Nutzungsgruppe = zu_nutzungsgruppe(Kulturgruppe)) |>
      summarise(Wahrscheinlichkeit = sum(Wahrscheinlichkeit), .groups = "drop") |>
      filter(Wahrscheinlichkeit > 0) |>
      mutate(Kulturgruppe_Folgejahr = gruppe)
  }), data.frame(
    Nutzungsgruppe = character(), Wahrscheinlichkeit = numeric(),
    Kulturgruppe_Folgejahr = character()
  ))
}
