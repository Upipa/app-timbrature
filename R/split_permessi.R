split_permessi <- function(permessi) {
  permessi <- permessi |>
    mutate(
      across(start_date_time:end_date_time, ~ with_tz(., "Europe/Rome")),
      intervallo_permesso = start_date_time %--% end_date_time
    )

  if (nrow(permessi) == 0) {
    return(tibble(
      time_off_reason_id = character(),
      giorno = ymd(),
      intervalli_temporali = interval()
    ))
  }

  permessi |>
    mutate(
      # Ogni permesso viene confrontato solo con i giorni che può coprire.
      intervallo_spezzato = map(intervallo_permesso, \(int) {
        giorni <- seq.Date(
          as_date(int_start(int)),
          as_date(int_end(int)),
          by = "day"
        )
        tibble(giorno = giorni) |>
          mutate(
            intervalli_temporali = int_diff(force_tz(
              c(giorno, last(giorno) + days(1)),
              tz = "Europe/Rome"
            )),
            intervalli_temporali = intersect(intervalli_temporali, int)
          ) |>
          drop_na(intervalli_temporali)
      })
    ) |>
    select(time_off_reason_id, intervallo_spezzato) |>
    unnest(intervallo_spezzato)
}
