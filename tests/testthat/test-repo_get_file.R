# Answer of the contents API for a file between 1 and 100 MB
large_file = list(name = "a.csv", sha = "abc", content = "", encoding = "none")

test_that("repo_get_file() reads files that the contents API returns without content", {
  local_mocked_bindings(
    ghclass_api_v3_req = function(endpoint, ...) {
      if (grepl("/contents/", endpoint))
        return(large_file)
      stopifnot(grepl("/git/blobs/", endpoint), list(...)[["file_sha"]] == "abc")
      list(content = "eCx5CjEsMgo=\n", encoding = "base64")
    }
  )

  res = repo_get_file("org/repo", "a.csv")

  expect_equal(as.vector(res), "x,y\n1,2\n")
  expect_equal(attr(res, "sha"), "abc")
})

test_that("large files are not downloaded to replace or delete them", {
  requests = sha = character()
  local_mocked_bindings(
    ghclass_api_v3_req = function(endpoint, ...) {
      requests <<- c(requests, endpoint)
      sha <<- c(sha, list(...)[["sha"]])
      large_file
    }
  )

  repo_put_file("org/repo", "a.csv", "new", verbose = FALSE)
  suppressMessages(repo_delete_file("org/repo", "a.csv"))

  expect_equal(requests, paste(c("GET", "PUT", "GET", "DELETE"), "/repos/:owner/:repo/contents/:path"))
  expect_equal(sha, c("abc", "abc"))
})
