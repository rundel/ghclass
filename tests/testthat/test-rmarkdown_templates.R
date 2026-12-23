test_that("rmarkdown templates can be drafted", {
  skip_if_not_installed("rmarkdown")

  for (template in c("rating", "review")) {
    file = file.path(withr::local_tempdir(), paste0(template, ".Rmd"))
    rmarkdown::draft(file, template = template, package = "ghclass", edit = FALSE)
    expect_true(file.exists(file))
  }
})
