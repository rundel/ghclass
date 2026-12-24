test_that("repo_modify_file() keeps backslashes in inserted content", {
  written = character()
  local_mocked_bindings(
    repo_get_file = function(...) "Title\nEnd\n",
    repo_put_file = function(repo, path, content, ...) {
      written <<- c(written, content)
      list(result = list(), error = NULL)
    }
  )

  repo_modify_file("org/repo", "a.tex", "End", "\\newpage\n", method = "before", verbose = FALSE)
  repo_modify_file("org/repo", "a.tex", "Title", " C:\\data\\1", method = "after", verbose = FALSE)

  expect_equal(written, c("Title\n\\newpage\nEnd\n", "Title C:\\data\\1\nEnd\n"))
})
