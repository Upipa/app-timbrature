#' Estrae la pianificazione mensile di un dipendente
#'
#' @param .anno anno numerico di cui estrarre la pianificazione
#' @param .mese label abbreviato del mese di cui estrarre la pianificazione
#' @param .user_id identificativo univoco del dipendente
#' @param pianificazione_tbl tibble della tabella pianificazione
#' @param permessi_tbl tibble della tabella permessi
#' @param causali_tbl tibble della tabella causali
#'
#' @return tabella gt adatta alla visualizzazione nell'applicazione

pianificazione <- function(
  .anno,
  .mese,
  .user_id,
  pianificazione_tbl,
  permessi_tbl,
  causali_tbl
) {
  if (
    length(.anno) != 1 || is.na(.anno) || length(.mese) != 1 || is.na(.mese)
  ) {
    stop("Anno e mese devono essere valorizzati.", call. = FALSE)
  }
  mese_num <- mese_numerico(.mese)
  if (length(mese_num) != 1) {
    stop("Mese non valido.", call. = FALSE)
  }
  giorni_nel_mese <- 1:days_in_month(ymd(str_glue("{.anno} {mese_num} 1")))

  month_interval_start <- force_tz(
    ymd(str_glue("{.anno} {mese_num} 1")),
    "Europe/Rome"
  )
  month_interval_end <- month_interval_start + months(1) - seconds(1)

  month_interval <- month_interval_start %--% month_interval_end

  giorni <- tibble(
    giorno = ymd(str_glue("{.anno} {mese_num} {giorni_nel_mese}"))
  ) |>
    mutate(
      intervalli_temporali = int_diff(force_tz(
        c(giorno, last(giorno) + days(1)),
        tz = "Europe/Rome"
      ))
    )

  pianificato <- pianificazione_tbl |>
    filter_user(.user_id) |>
    filter(
      year(start_date_time) == .anno,
      month(start_date_time) == mese_num
    ) |>
    daily_summarise(
      start_date_time,
      pianificato,
      as.duration(end_date_time - start_date_time) -
        coalesce(
          as.duration(activities_end_date_time - activities_start_date_time),
          as.duration(0)
        ),
      until_today = FALSE
    ) |>
    mutate(
      pianificato = pianificato / 3600
    )

  permessi <- permessi_tbl |>
    filter_user(.user_id) |>
    filter(int_overlaps(start_date_time %--% end_date_time, month_interval)) |>
    split_permessi() |>
    left_join(causali_tbl, join_by(time_off_reason_id == id))

  if (nrow(permessi) > 0) {
    permessi <- permessi |>
      rename(causale = display_name) |>
      select(causale, intervalli_temporali) |>
      mutate(
        durata = int_length(intervalli_temporali)
      ) |>
      filter(durata > 0) |> # per come è costruito il codice compaiono intervalli nulli nei boundary del permesso. Li filtro via
      mutate(
        durata = durata / 3600
      ) |>
      mutate(giorno = date(int_start(intervalli_temporali))) |>
      pivot_wider(
        id_cols = giorno,
        names_from = causale,
        values_from = durata,
        values_fn = sum
      )
  } else {
    permessi <- tibble(giorno = ymd())
  }

  pianificato_tab <- giorni |>
    left_join(pianificato, join_by(giorno)) |>
    left_join(permessi, join_by(giorno)) |>
    mutate(
      across(!giorno:pianificato, ~ pmin(., pianificato))
    ) |>
    rename(Pianificato = pianificato) |>
    select(-intervalli_temporali) |>
    pivot_longer(-giorno, names_to = "causale", values_to = "durata") |>
    mutate(
      giorno = str_c(
        wday(giorno, label = TRUE),
        " ",
        day(giorno)
      )
    ) |>
    pivot_wider(id_cols = causale, values_from = durata, names_from = giorno)

  pianificato_tab |>
    gt(rowname_col = "causale") |>
    fmt_duration(input_units = "hours") |>
    sub_missing(missing_text = "") |>
    tab_style_body(
      list(
        cell_fill(bs_get_variables(planning_theme, "primary")),
        cell_text(bs_get_contrast(planning_theme, "primary"))
      ),
      rows = 1,
      fn = \(x) !is.na(x)
    ) |>
    tab_style_body(
      list(
        cell_fill(bs_get_variables(planning_theme, "secondary")),
        cell_text(bs_get_contrast(planning_theme, "secondary"))
      ),
      rows = causale != "Pianificato",
      fn = \(x) !is.na(x)
    ) |>
    opt_stylize()
}
