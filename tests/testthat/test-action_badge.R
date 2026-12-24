test_that("action_remove_badge() only removes workflow badges with a matching name", {
  cran = "[![CRAN](https://www.r-pkg.org/badges/version/pkg)](https://cran.r-project.org/package=pkg)"
  url = "https://github.com/org/repo/actions"
  # Tools like pandoc can wrap the name of a badge
  style = paste0("[![code\nstyle](", url, "/workflows/style.yaml/badge.svg)](", url, "/workflows/style.yaml)")
  check = paste0("[![R-check](", url, "/workflows/check.yaml/badge.svg)](", url, "/workflows/check.yaml)")
  text = paste0("See [all runs](", url, ").")

  written = NULL
  local_mocked_bindings(
    repo_get_file = function(...) paste(cran, style, check, text, sep = "\n"),
    repo_put_file = function(repo, path, content, ...) {
      written <<- content
      list(result = list(), error = NULL)
    }
  )
  remaining = function(...) {
    suppressMessages(action_remove_badge("org/repo", ...))
    gsub("\n+", "\n", written)
  }

  expect_equal(remaining(), paste(cran, text, sep = "\n"))
  expect_equal(remaining("R-check"), paste(cran, style, text, sep = "\n"))
  expect_equal(remaining(".*check"), paste(cran, style, text, sep = "\n"))
  expect_equal(remaining("code\\sstyle|R-check"), paste(cran, text, sep = "\n"))
})
