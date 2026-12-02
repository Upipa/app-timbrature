server <- function(input, output, session) {
    opts <- parseQueryString(isolate(session$clientData$url_search))
    if (is.null(opts$code)) {
        return()
    }

    auth_result <- tryCatch(
        {
            if (!oauth_state_is_valid(session, opts$state)) {
                stop("Stato OAuth non valido.", call. = FALSE)
            }
            token <- get_azure_token(
                resource,
                tenant,
                app,
                password = pwd,
                auth_type = "authorization_code",
                authorize_args = list(redirect_uri = redirect),
                version = 2,
                use_cache = FALSE,
                auth_code = opts$code
            )
            list(user = authenticate_user(token))
        },
        error = function(e) list(error = e)
    )

    updateQueryString("?", mode = "replace", session = session)

    if (!is.null(auth_result$error)) {
        error(
            log,
            str_glue(
                "Autenticazione fallita: {conditionMessage(auth_result$error)}"
            )
        )
        showNotification(
            conditionMessage(auth_result$error),
            type = "error",
            duration = NULL
        )
        if (
            !grepl(
                "non autorizzato",
                conditionMessage(auth_result$error),
                fixed = TRUE
            )
        ) {
            session$reload()
        }
        return()
    }

    user <- auth_result$user
    selected_user_id <- reactiveVal(user$user_id)

    output$ruolo <- reactive(user$ruolo)
    outputOptions(output, "ruolo", suspendWhenHidden = FALSE)

    output$dipendente_selector <- renderUI({
        if (user$ruolo == "admin") {
            selectInput(
                "dipendente",
                "Dipendente",
                dipendente_choices,
                selected = user$display_name
            )
        }
    })

    observeEvent(input$dipendente, {
        req(user$ruolo == "admin", input$dipendente)
        selected <- utenti |>
            filter(display_name == input$dipendente)
        req(nrow(selected) == 1)
        selected_user_id(selected$user_id)
    })

    banca_ore_utente <- reactive({
        banca_ore(
            selected_user_id(),
            timbrature_source$data(),
            pianificazione_source$data(),
            pause_source$data(),
            permessi_source$data(),
            causali_source$data(),
            trasferte_source$data()
        )
    }) |>
        bindCache(
            selected_user_id(),
            timbrature_source$version(),
            pianificazione_source$version(),
            pause_source$version(),
            permessi_source$version(),
            causali_source$version(),
            trasferte_source$version()
        )

    output$banca_ore <- renderText({
        scales::number(
            banca_ore_utente(),
            scale_cut = scales::cut_time_scale()
        )
    })

    turniPanelServer(
        "turni_panel",
        selected_user_id,
        reactive(input$anno),
        reactive(input$mese),
        timbrature_source$data,
        pianificazione_source$data,
        pause_source$data,
        permessi_source$data,
        causali_source$data
    )

    trasfertePanelServer(
        "trasferte_panel",
        selected_user_id,
        reactive(input$anno),
        reactive(input$mese),
        trasferte_source$data,
        percorsi_source$data,
        refresh_trasferte = trasferte_source$refresh
    )

    session$onSessionEnded(function() {
        debug(log, "Sessione terminata")
    })
}
