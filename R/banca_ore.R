#' Calcola la Banca ore
#'
#' Funzione che dato l'identificativo di un dipendente calcola la sua banca ore.
#'
#' @param .user_id identificativo univoco del dipendente
#' @param timbrature_tbl tibble della tabella timbrature
#' @param pianificazione_tbl tibble della tabella pianificazione
#' @param pause_tbl tibble della tabella pause
#' @param permessi_tbl tibble della tabella permessi
#' @param causali_tbl tibble della tabella causali
#' @param trasferte_tbl tibble della tabella trasferte
#'
#' @return numerico con numero di secondi nella banca ore

banca_ore <- function(
  .user_id,
  timbrature_tbl,
  pianificazione_tbl,
  pause_tbl,
  permessi_tbl,
  causali_tbl,
  trasferte_tbl
) {
  anno_inizio_banca_ore <- 2026

  timbrature_utente <- timbrature_tbl |>
    filter(year(clock_in_event_date_time) >= anno_inizio_banca_ore) |>
    filter_user(.user_id)

  giorni_timbrature_aperte <- timbrature_utente |>
    filter(is.na(clock_out_event_date_time)) |>
    transmute(giorno = date(clock_in_event_date_time)) |>
    distinct() |>
    pull(giorno)

  timbrato <- timbrature_utente |>
    daily_summarise(
      clock_in_event_date_time,
      timbrato,
      as.duration(clock_out_event_date_time - clock_in_event_date_time)
    )

  durata_pause <- timbrature_utente |>
    left_join(pause_tbl, join_by(id), relationship = "many-to-many") |>
    daily_summarise(
      clock_in_event_date_time,
      durata_pause,
      as.duration(breaks_end_date_time - breaks_start_date_time)
    )

  pianificato <- pianificazione_tbl |>
    filter(year(end_date_time) >= anno_inizio_banca_ore) |>
    filter_user(.user_id) |>
    daily_summarise(
      start_date_time,
      pianificato,
      as.duration(end_date_time - start_date_time) -
        coalesce(
          as.duration(activities_end_date_time - activities_start_date_time),
          as.duration(0)
        )
    ) |>
    filter(!giorno %in% giorni_timbrature_aperte)

  permessi <- permessi_tbl |>
    filter(year(end_date_time) >= anno_inizio_banca_ore) |>
    filter_user(.user_id) |>
    split_permessi() |>
    left_join(
      causali_tbl,
      join_by(time_off_reason_id == id),
      suffix = c("", ".y"),
      relationship = "many-to-one"
    ) |>
    filter(is_active, riduce_pianificazione) |>
    select(-display_name) |>
    daily_summarise(
      giorno,
      permessi,
      int_length(intervalli_temporali)
    ) |>
    filter(permessi > 0)

  trasferte <- trasferte_tbl |>
    filter(year(data) >= anno_inizio_banca_ore) |>
    filter_user(.user_id) |>
    daily_summarise(
      data,
      trasferte,
      tempo * moltiplicatore_t * 3600
    )

  banca_ore_accumulata <- timbrato |>
    full_join(durata_pause, join_by(giorno), relationship = "one-to-one") |>
    full_join(pianificato, join_by(giorno), relationship = "one-to-one") |>
    full_join(permessi, join_by(giorno), relationship = "one-to-one") |>
    full_join(trasferte, join_by(giorno), relationship = "one-to-one") |>
    mutate(
      across(-giorno, ~ coalesce(., 0)),
      lavorato = timbrato - durata_pause + trasferte,
      pianificato_meno_permessi = pmax(pianificato - permessi, 0),
      banca_ore = (lavorato - pianificato_meno_permessi)
    ) |>
    summarise(banca_ore = sum(banca_ore)) |>
    pull(banca_ore)

  banca_ore_base <- utenti |>
    filter(user_id == .user_id) |>
    pull(banca_ore_iniziale_2026)

  banca_ore_base * 3600 + banca_ore_accumulata
}
