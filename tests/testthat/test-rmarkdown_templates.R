test_that("rmarkdown templates can be drafted", {
  skip_if_not_installed("rmarkdown")

  templates = c("rating", "review")
  for (tmpl in templates) {
    tmp = withr::local_tempdir()
    out_file = file.path(tmp, paste0("test-", tmpl, ".Rmd"))

    pkg_tmpl = system.file("rmarkdown", "templates", tmpl, package = "ghclass")
    if (nzchar(pkg_tmpl)) {
      res = rmarkdown::draft(
        file = out_file,
        template = tmpl,
        package = "ghclass",
        edit = FALSE
      )
    } else {
      res = rmarkdown::draft(
        file = out_file,
        template = testthat::test_path("..", "..", "inst", "rmarkdown", "templates", tmpl),
        edit = FALSE
      )
    }

    expect_true(file.exists(res))
    expect_equal(normalizePath(res, winslash = "/"), normalizePath(out_file, winslash = "/"))
  }
})
