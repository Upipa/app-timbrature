test_that("un permesso multi-giorno viene suddiviso solo nei giorni coperti", {
  result <- make_permessi(
    date = "2026-03-28",
    start_time = "12:00:00"
  ) |>
    mutate(
      end_date_time = ymd_hms("2026-03-30 12:00:00", tz = "Europe/Rome")
    ) |>
    split_permessi()

  expect_equal(result$giorno, ymd(c("2026-03-28", "2026-03-29", "2026-03-30")))
  expect_equal(int_length(result$intervalli_temporali) / 3600, c(12, 23, 12))
  expect_equal(sum(int_length(result$intervalli_temporali)), 47 * 3600)
})

test_that("lo split considera correttamente il cambio dell'ora legale", {
  result <- make_permessi(
    date = "2026-03-29",
    start_time = "00:00:00"
  ) |>
    mutate(
      end_date_time = ymd_hms("2026-03-30 00:00:00", tz = "Europe/Rome")
    ) |>
    split_permessi() |>
    filter(int_length(intervalli_temporali) > 0)

  expect_equal(nrow(result), 1)
  expect_equal(int_length(result$intervalli_temporali) / 3600, 23)
})

test_that("una tabella vuota mantiene lo schema atteso", {
  result <- empty_permessi() |>
    split_permessi()

  expect_equal(nrow(result), 0)
  expect_named(
    result,
    c("time_off_reason_id", "giorno", "intervalli_temporali")
  )
})
