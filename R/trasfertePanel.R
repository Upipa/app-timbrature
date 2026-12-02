#' Pannello delle trasferte
#'
#' Pannello per la visualizzazione delle trasferte del mese e dei percorsi
#' @param id id character del pannello. Serve solo come riferimento per la parte server del modulo

trasfertePanelUI <- function(id) {
  ns <- NS(id)

  nav_panel(
    "Trasferte",
    card(
      card_header("Percorsi"),
      gt_output(ns("percorsi"))
    ),
    card(
      card_header("Trasferte del mese"),
      gt_output(ns("trasferte_mese")),
      min_height = "33%"
    ),
    tags$script(HTML(sprintf(
      "
      (function(){
        var nsPrefix = '%s';                    // es: 'trasferte_panel-'
        var btnIdPrefix = '%s';                // es: 'trasferte_panel-aggiungi_trasferta_'

        document.addEventListener('click', function(e){
          var btn = e.target.closest('button[id^=\"' + btnIdPrefix + '\"]');
          if (btn) {
            // invia l'id del bottone cliccato a Shiny con il nome namespaced
            Shiny.setInputValue(nsPrefix + 'aggiungi_trasferta_click', btn.id, {priority: 'event'});
          }
        });
      })();
    ",
      ns(""),
      ns("aggiungi_trasferta_")
    ))),
    tags$span(style = "display:none;", icon("plus")) # Modo brutto per assicurarsi che venga caricato il necessario per font awesome allo stesso modo di come farebbe normalmente shiny
  )
}

#' Server del pannello Trasferte
#'
#' Si occupa della logica server di filtraggio dei dati in base ai filtri selezionati dalla sidebar
#'
#' @param id id character del pannello trasferte da gestire
#' @param dipendente reactive con l'identificativo univoco del dipendente
#' @param anno anno numerico su cui filtrare la visuale
#' @param mese mese character abbreviato su cui filtrare i dati
#' @param trasferte_poll reactive con i dati della tabella trasferte
#' @param percorsi_poll reactive con i dati della tabella percorsi
#' @param refresh_trasferte funzione per rileggere subito le trasferte dopo un inserimento

trasfertePanelServer <- function(
  id,
  dipendente,
  anno,
  mese,
  trasferte_poll,
  percorsi_poll,
  refresh_trasferte
) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    insert_enabled <- reactiveVal(FALSE)

    id_percorso <- reactive({
      input$aggiungi_trasferta_click |>
        str_extract("\\d+$") |>
        as.numeric()
    })

    observe({
      req(mese(), anno(), id_percorso())
      insert_enabled(TRUE)
      min_date <- make_date(
        year = anno(),
        month = mese_numerico(mese()),
        day = 1
      )
      max_date <- (min_date %m+% months(1)) - days(1)
      giorni_seq <- seq.Date(min_date, max_date, by = "day")
      choices_giorni <- setNames(
        giorni_seq,
        str_c(
          wday(giorni_seq, label = TRUE),
          " ",
          day(giorni_seq)
        )
      )
      label_giorno <- str_glue(
        "In quale giorno hai svolto la trasferta? ({mese()} {anno()})"
      )

      showModal(
        modalDialog(
          selectInput(
            ns("giorno_trasferta"),
            label = label_giorno,
            choices = choices_giorni,
            selected = as.character(min_date)
          ),
          selectInput(
            ns("moltiplicatore_t"),
            "Quante volte devo aggiungere il tempo di viaggio al tuo tempo lavorato?",
            choices = c(2:0)
          ),
          selectInput(
            ns("moltiplicatore_km"),
            "Quale tratta ti deve essere rimborsata?",
            choices = c(
              "Andata e ritorno" = 2,
              "Solo uno dei sensi" = 1,
              "Nessuna (es. passaggio da un'altra persona)" = 0
            )
          ),
          textAreaInput(
            ns("note_trasferta"),
            "Note aggiuntive (facoltativo)"
          ),
          layout_column_wrap(
            value_box(
              "Tempo lavoro aggiunto",
              textOutput(ns("tempo_aggiunto")),
              showcase = bs_icon("clock")
            ),
            value_box(
              textOutput(ns("titolo_rimborso")),
              textOutput(ns("euro_aggiunti")),
              showcase = bs_icon("currency-euro")
            )
          ),
          footer = actionButton(
            ns("aggiungi_trasferta"),
            "Aggiungi trasferta"
          ),
          easyClose = TRUE
        )
      )
    }) |>
      bindEvent(input$aggiungi_trasferta_click)

    observe({
      req(insert_enabled(), dipendente(), input$giorno_trasferta)
      insert_enabled(FALSE)

      percorso <- percorsi_poll() |>
        filter(id == !!id_percorso())
      if (nrow(percorso) != 1) {
        showNotification("Percorso non valido.", type = "error")
        return()
      }

      giorno <- as.Date(input$giorno_trasferta)
      moltiplicatore_t <- as.numeric(input$moltiplicatore_t)
      moltiplicatore_km <- as.numeric(input$moltiplicatore_km)
      if (
        is.na(giorno) ||
          !moltiplicatore_t %in% 0:2 ||
          !moltiplicatore_km %in% 0:2
      ) {
        showNotification("Dati della trasferta non validi.", type = "error")
        return()
      }

      trasferta_da_aggiungere <- percorso |>
        select(-id, -last_modified_date_time) |>
        mutate(
          data = giorno,
          user_id = dipendente(),
          moltiplicatore_t = moltiplicatore_t,
          moltiplicatore_km = moltiplicatore_km,
          note = input$note_trasferta
        )

      tryCatch(
        {
          dbAppendTable(pool, "trasferte", trasferta_da_aggiungere)
          refresh_trasferte()
          info(log, "Nuova trasferta inserita")
          removeModal()
        },
        error = function(e) {
          error(
            log,
            str_glue("Errore inserimento trasferta: {conditionMessage(e)}")
          )
          showNotification(
            "Errore durante l'inserimento della trasferta. Riprova.",
            type = "error",
            duration = NULL
          )
        }
      )
    }) |>
      bindEvent(input$aggiungi_trasferta)

    output$tempo_aggiunto <- renderText({
      tempo <- percorsi_poll() |>
        filter(id == !!id_percorso()) |>
        pull(tempo)

      vec_fmt_duration(
        tempo * as.numeric(input$moltiplicatore_t),
        input_units = "hours",
        output_units = c("hours", "minutes"),
        locale = "it"
      )
    })

    output$euro_aggiunti <- renderText({
      distanza <- percorsi_poll() |>
        filter(id == !!id_percorso()) |>
        pull(distanza)

      vec_fmt_currency(
        distanza * rimborso_km * as.numeric(input$moltiplicatore_km),
        locale = "it",
        output = "plain"
      )
    })

    output$percorsi <- render_gt(
      {
        percorsi_poll() |>
          mutate(
            button = str_glue("aggiungi_trasferta_{id}"),
            button = ns(button),
            button = str_glue(
              '<button id=\"{button}\" type=\"button\" class=\"btn btn-default action-button\">\n  <i class=\"fas fa-plus\" role=\"presentation\" aria-label=\"plus icon\"></i>\n</button>'
            )
          ) |>
          gt() |>
          cols_hide(c(id, last_modified_date_time)) |>
          cols_move(ente_di_partenza, localita_di_partenza) |>
          cols_move(ente_di_arrivo, localita_di_arrivo) |>
          cols_label(
            localita_di_partenza = "Località partenza",
            ente_di_partenza = "Ente partenza",
            indirizzo_di_partenza = "Indirizzo partenza",
            localita_di_arrivo = "Località arrivo",
            ente_di_arrivo = "Ente arrivo",
            indirizzo_di_arrivo = "Indirizzo arrivo",
            distanza = "Distanza",
            tempo = "Tempo di viaggio",
            button = ""
          ) |>
          fmt_number(
            distanza,
            decimals = 1,
            pattern = "{x} km"
          ) |>
          fmt_markdown(button) |>
          fmt_duration(
            tempo,
            input_units = "hours",
            output_units = c("hours", "minutes")
          ) |>
          sub_missing() |>
          opt_interactive(
            use_filters = TRUE
          )
      }
    )

    output$trasferte_mese <- render_gt({
      req(dipendente(), anno(), mese())
      trasferte_tbl <- trasferte_poll() |>
        filter_user(dipendente()) |>
        filter(
          year(data) == !!anno(),
          month(data) == !!mese_numerico(mese())
        ) |>
        mutate(
          rimborso = rimborso_km * distanza * moltiplicatore_km,
          tempo_lavoro = tempo * moltiplicatore_t
        ) |>
        mutate(
          data = str_c(
            wday(data, label = TRUE),
            " ",
            day(data)
          )
        )

      trasferte_tbl |>
        gt() |>
        cols_hide(c(
          id,
          user_id,
          last_modified_date_time,
          moltiplicatore_t,
          moltiplicatore_km,
          distanza,
          tempo
        )) |>
        cols_label(
          data = "Giorno",
          localita_di_partenza = "Località partenza",
          ente_di_partenza = "Ente partenza",
          indirizzo_di_partenza = "Indirizzo partenza",
          localita_di_arrivo = "Località arrivo",
          ente_di_arrivo = "Ente arrivo",
          indirizzo_di_arrivo = "Indirizzo arrivo",
          rimborso = "Rimborso",
          tempo_lavoro = "Tempo lavoro aggiunto",
          note = "Note"
        ) |>
        sub_missing() |>
        fmt_currency(rimborso, locale = "it") |>
        fmt_duration(
          tempo_lavoro,
          input_units = "hours",
          output_units = c("hours", "minutes")
        )
    })
  })
}
