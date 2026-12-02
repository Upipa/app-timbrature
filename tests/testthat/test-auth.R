test_that("lo state OAuth deve corrispondere al cookie della sessione", {
  session <- list(
    request = list(
      HTTP_COOKIE = "altro=1; timbrature_oauth_state=abc123; token=xyz"
    )
  )

  expect_true(oauth_state_is_valid(session, "abc123"))
  expect_false(oauth_state_is_valid(session, "diverso"))
  expect_false(oauth_state_is_valid(session, NULL))
  expect_false(oauth_state_is_valid(list(request = list()), "abc123"))
})
