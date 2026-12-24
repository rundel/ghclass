test_that("repo_exists() does not treat a difference in case as a rename", {
  local_status_output()
  local_mocked_bindings(
    github_api_repo = function(repo) list(full_name = "Org/HW1")
  )

  out = cli::cli_fmt(res <- repo_exists(c("org/hw1", "org/old"), strict = TRUE))

  expect_equal(res, c(TRUE, FALSE))
  expect_equal(out, "i Repo \"org/old\" has been renamed to \"Org/HW1\".")
})
