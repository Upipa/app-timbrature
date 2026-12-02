#' Sorgente dati aggiornata periodicamente
#'
#' Condivide dati e controlli tra le sessioni quando viene creata in global.R.
#' Conteggio e timestamp massimo rilevano inserimenti, aggiornamenti e
#' cancellazioni. check_table permette alle pause di ereditare la versione
#' dalla tabella timbrature.
poll <- function(
  src,
  table_name,
  intervalMillis,
  session = NULL,
  check_table = table_name
) {
  read_data <- function() {
    tbl(src, table_name) |>
      collect() |>
      mutate(across(where(is.POSIXct), ~ with_tz(., "Europe/Rome")))
  }

  read_version <- function() {
    tbl(src, check_table) |>
      summarise(
        n = n(),
        version = max(last_modified_date_time, na.rm = TRUE)
      ) |>
      collect()
  }

  data_store <- shiny::reactiveVal(read_data())
  version_store <- shiny::reactiveVal(read_version())

  refresh <- function() {
    new_data <- read_data()
    new_version <- read_version()
    data_store(new_data)
    version_store(new_version)
    invisible(new_data)
  }

  shiny::observe({
    shiny::invalidateLater(intervalMillis, session)
    new_version <- tryCatch(
      read_version(),
      error = function(e) {
        log4r::error(
          log,
          stringr::str_glue(
            "Errore controllo tabella {table_name}: {conditionMessage(e)}"
          )
        )
        NULL
      }
    )
    if (!is.null(new_version) && !identical(new_version, version_store())) {
      refresh()
      log4r::debug(log, stringr::str_glue("Aggiornata tabella {table_name}"))
    }
  })

  list(
    data = shiny::reactive(data_store()),
    version = shiny::reactive(version_store()),
    refresh = refresh
  )
}
