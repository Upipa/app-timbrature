test_that("permessi con la stessa causale nello stesso giorno vengono sommati", {
  permessi <- bind_rows(
    make_permessi(start_time = "08:00:00", end_time = "10:00:00"),
    make_permessi(start_time = "12:00:00", end_time = "15:00:00")
  )

  result <- pianificazione(
    2026,
    "mar",
    test_user_id,
    make_pianificazione(start_time = "08:00:00", end_time = "16:00:00"),
    permessi,
    make_causali()
  )

  dati <- result[["_data"]]
  ferie <- dati |>
    filter(causale == "Ferie") |>
    select(-causale)
  expect_equal(sum(as.numeric(unlist(ferie)), na.rm = TRUE), 5)
})

test_that("pianificazione rifiuta filtri temporali mancanti", {
  expect_error(
    pianificazione(
      NA,
      "mar",
      test_user_id,
      empty_pianificazione(),
      empty_permessi(),
      empty_causali()
    ),
    "Anno e mese"
  )
})
