build_auth_redirect <- function() {
  state <- paste(openssl::rand_bytes(24), collapse = "")
  auth_uri <- AzureAuth::build_authorization_uri(
    resource,
    tenant,
    app,
    redirect_uri = redirect,
    version = 2,
    state = state
  )
  secure <- if (grepl("^https://", redirect)) "; Secure" else ""
  tags$script(HTML(sprintf(
    "document.cookie = 'timbrature_oauth_state=%s; Path=/; SameSite=Lax%s'; location.replace(%s);",
    state,
    secure,
    jsonlite::toJSON(auth_uri, auto_unbox = TRUE)
  )))
}

oauth_state_is_valid <- function(session, state) {
  if (is.null(state) || !nzchar(state)) {
    return(FALSE)
  }
  cookies <- session$request$HTTP_COOKIE
  if (is.null(cookies)) {
    return(FALSE)
  }
  cookie_state <- stringr::str_match(
    cookies,
    "(?:^|;\\s*)timbrature_oauth_state=([^;]+)"
  )[, 2]
  !is.na(cookie_state) && identical(cookie_state, state)
}

authenticate_user <- function(token) {
  graph_id <- AzureGraph::ms_graph$new(token = token)$get_user()$properties$id
  user <- utenti |>
    filter(user_id == graph_id)
  if (nrow(user) != 1) {
    stop(
      "Utente non autorizzato o non univoco nella tabella utenti.",
      call. = FALSE
    )
  }
  user
}
