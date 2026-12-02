#' Filtra i dati per identificativo utente
#'
#' @param df data frame contenente la colonna user_id
#' @param .user_id identificativo univoco dell'utente
filter_user <- function(df, .user_id) {
  if (length(.user_id) != 1 || is.na(.user_id)) {
    stop("È necessario un solo user_id valido.", call. = FALSE)
  }
  df |>
    filter(user_id == .user_id)
}
