mock_org_db <- function(code_taken = FALSE, env = parent.frame()) {
  calls <- new.env()
  calls$insert <- NULL
  calls$code_checks <- 0L
  local_mocked_bindings(
    dbGetQuery = function(con, statement, params = NULL, ...) {
      if (grepl("^INSERT", statement)) {
        calls$insert <- params
        return(data.frame(organization_id = 7L))
      }
      if (grepl("lower(organization_code)", statement, fixed = TRUE)) {
        calls$code_checks <- calls$code_checks + 1L
        return(data.frame(organization_id = if (code_taken) 1L else integer()))
      }
      data.frame(organization_id = integer())
    },
    .package = "DBI",
    .env = env
  )
  calls
}

test_that("an organization can be added without a code", {
  calls <- mock_org_db()
  expect_message(addACOrg("Test org", con = "con"), "Test org")
  expect_identical(calls$insert[[2]], NA_character_)
  expect_identical(calls$code_checks, 0L)
})

test_that("an organization code is trimmed, checked and stored", {
  calls <- mock_org_db()
  expect_message(addACOrg("Test org", con = "con", organization_code = " TST "), "Test org")
  expect_identical(calls$insert[[2]], "TST")
  expect_identical(calls$code_checks, 1L)
})

test_that("blank and duplicate organization codes are refused", {
  mock_org_db(code_taken = TRUE)
  expect_error(addACOrg("Test org", con = "con", organization_code = " "), "non-empty")
  expect_error(addACOrg("Test org", con = "con", organization_code = "tst"), "already an organization")
})
