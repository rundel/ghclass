local_files = function(..., .local_envir = parent.frame()) {
  withr::local_dir(withr::local_tempdir(.local_envir = .local_envir), .local_envir = .local_envir)
  contents = list(...)
  for (name in names(contents)) {
    fs::dir_create(fs::path_dir(name))
    writeBin(contents[[name]], name)
  }
  names(contents)
}

# Records the commits that would be made, existing gives the paths already in the repo
local_mock_repo = function(existing = character(), sha = "head", commit = NULL, .env = parent.frame()) {
  calls = new.env()
  calls[["commits"]] = list()
  calls[["puts"]] = list()

  local_mocked_bindings(
    file_exists = function(repo, path, branch = NULL) path %in% existing,
    repo_head = function(repo, branch = NULL) {
      list(branch = if (is.null(branch)) "main" else branch, sha = sha)
    },
    github_api_repo_tree = function(repo, sha) {
      calls[["tree_sha"]] = sha
      list(tree = purrr::map(existing, ~list(path = .x)))
    },
    repo_put_file = function(repo, path, content, message, branch, verbose) {
      calls[["puts"]] = c(calls[["puts"]], list(list(repo = repo, path = path, message = message)))
      ok_result(list(commit = list(sha = "first")))
    },
    github_api_commit_files = function(repo, branch, head, path, content, message) {
      calls[["commits"]] = c(calls[["commits"]], list(
        list(repo = repo, branch = branch, head = head, path = path, content = content, message = message)
      ))
      if (is.function(commit)) commit(repo) else list(oid = "new")
    },
    .env = .env
  )

  calls
}

test_that("multiple files are added in one commit per repo", {
  local_status_output()
  files = local_files(a.txt = charToRaw("a"), b.bin = as.raw(c(0, 255)), empty = raw())
  calls = local_mock_repo()

  out = cli::cli_fmt(res <- repo_add_file(c("org/r1", "org/r2"), files, repo_folder = "d"))

  expect_equal(purrr::map_chr(calls[["commits"]], "repo"), c("org/r1", "org/r2"))
  expect_length(calls[["puts"]], 0)
  commit = calls[["commits"]][[1]]
  expect_equal(commit[["path"]], c("d/a.txt", "d/b.bin", "d/empty"))
  expect_equal(commit[["content"]], list(charToRaw("a"), as.raw(c(0, 255)), raw()))
  expect_equal(commit[["message"]], "Adding 3 files")
  expect_equal(commit[c("branch", "head")], list(branch = "main", head = "head"))
  expect_equal(calls[["tree_sha"]], "head")
  expect_length(out, 6)
  expect_equal(lengths(res), c(3, 3))
})

test_that("a single file still uses repo_put_file()", {
  local_status_output()
  file = local_files(a.txt = charToRaw("a"))
  calls = local_mock_repo()

  cli::cli_fmt(repo_add_file("org/r1", file))
  expect_length(calls[["puts"]], 1)
  expect_null(calls[["puts"]][[1]][["message"]])
  expect_length(calls[["commits"]], 0)
})

test_that("existing files are only replaced when overwrite = TRUE", {
  local_status_output()
  files = local_files(a.txt = charToRaw("a"), b.txt = charToRaw("b"), c.txt = charToRaw("c"))
  calls = local_mock_repo(existing = "b.txt")

  out = cli::cli_fmt(with_progress(res <- repo_add_file("org/r1", files)))
  expect_equal(calls[["commits"]][[1]][["path"]], c("a.txt", "c.txt"))
  expect_equal(purrr::map_lgl(res[[1]], failed), c(FALSE, TRUE, FALSE))
  expect_equal(out[1], "x Failed to add file \"b.txt\" to repo \"org/r1\".")
  expect_equal(out[length(out)], "x Added 2 of 3 files, 1 failed")

  cli::cli_fmt(repo_add_file("org/r1", files, overwrite = TRUE))
  expect_equal(calls[["commits"]][[2]][["path"]], files)

  calls = local_mock_repo(existing = files)
  cli::cli_fmt(res <- repo_add_file("org/r1", files))
  expect_length(calls[["commits"]], 0)
  expect_true(all(purrr::map_lgl(res[[1]], failed)))
})

test_that("a failed commit only affects its own repo", {
  local_status_output()
  files = local_files(a.txt = charToRaw("a"), b.txt = charToRaw("b"))
  local_mock_repo(commit = function(repo) {
    if (repo == "org/r1") stop("Expected branch to point to \"head\" but it did not.")
    list(oid = "new")
  })

  out = cli::cli_fmt(with_progress(res <- repo_add_file(c("org/r1", "org/r2"), files)))
  expect_true(all(purrr::map_lgl(res[[1]], failed)))
  expect_true(all(purrr::map_lgl(res[[2]], succeeded)))
  expect_equal(out[length(out)], "x Added 2 of 4 files, 2 failed")
})

test_that("a rate limited commit stops the remaining repos", {
  local_status_output()
  files = local_files(a.txt = charToRaw("a"), b.txt = charToRaw("b"))
  calls = local_mock_repo(commit = function(repo) {
    cli::cli_abort("secondary rate limit", class = "ghclass_graphql_rate_limit")
  })

  cli::cli_fmt(
    expect_error(repo_add_file(c("org/r1", "org/r2"), files), class = "ghclass_rate_limit_error")
  )
  expect_length(calls[["commits"]], 1)
})

test_that("the first file is added separately to an empty repo", {
  local_status_output()
  files = local_files(a.txt = charToRaw("a"), b.txt = charToRaw("b"), c.txt = charToRaw("c"))
  calls = local_mock_repo(sha = NULL)

  cli::cli_fmt(res <- repo_add_file("org/r1", files))
  expect_equal(calls[["puts"]][[1]][["path"]], "a.txt")
  expect_equal(calls[["commits"]][[1]][c("head", "path")], list(head = "first", path = c("b.txt", "c.txt")))
  expect_true(all(purrr::map_lgl(res[[1]], succeeded)))
})

test_that("files that map to the same path are rejected before any request", {
  files = local_files("x/a.txt" = charToRaw("a"), "y/a.txt" = charToRaw("b"))
  calls = local_mock_repo()
  expect_error(repo_add_file("org/r1", files), "same path")
  expect_length(calls[["commits"]], 0)

  local_status_output()
  cli::cli_fmt(repo_add_file("org/r1", files, preserve_path = TRUE))
  expect_equal(calls[["commits"]][[1]][["path"]], files)
})

test_that("github_api_commit_files() encodes files and checks for a commit", {
  sent = NULL
  response = list(data = list(createCommitOnBranch = list(commit = list(oid = "new"))))
  local_mocked_bindings(
    github_api_v4_graphql = function(query, variables) {
      sent <<- variables[["input"]]
      response
    }
  )
  commit = function(message) {
    github_api_commit_files("org/r1", "main", "head", c("a", "b"), list(as.raw(c(0, 255)), raw()), message)
  }

  expect_equal(commit("Title\n\nBody\nmore"), list(oid = "new"))
  expect_equal(sent[["message"]], list(headline = "Title", body = "Body\nmore"))
  expect_equal(
    sent[["fileChanges"]][["additions"]],
    list(list(path = "a", contents = "AP8="), list(path = "b", contents = ""))
  )

  response = list(data = NULL)
  expect_error(commit("Title"), "did not create the commit")
  expect_equal(sent[["message"]], list(headline = "Title", body = ""))
})

test_that("github_api_v4_graphql() reports gateway, rate limit, and query errors", {
  status = 504L
  content = ""
  local_mocked_bindings(github_get_token = function() "token")
  local_mocked_bindings(
    POST = function(...) structure(list(status_code = status, headers = list()), class = "response"),
    content = function(...) content,
    .package = "httr"
  )

  expect_error(github_api_v4_graphql("query"), class = "ghclass_graphql_timeout")

  status = 500L
  expect_error(github_api_v4_graphql("query"), "500.*Internal Server Error")

  status = 403L
  content = list(message = "You have exceeded a secondary rate limit.")
  err = tryCatch(github_api_v4_graphql("query", max_retries = 0), error = identity)
  expect_true(is_rate_limit_error(err))

  content = list(message = "Resource not accessible")
  err = tryCatch(github_api_v4_graphql("query", max_retries = 0), error = identity)
  expect_match(conditionMessage(err), "Resource not accessible")
  expect_false(is_rate_limit_error(err))

  status = 200L
  content = list(errors = list(list(message = "Bad {path}")))
  expect_error(github_api_v4_graphql("query"), "Bad {path}", fixed = TRUE)
})

test_that("a warning is given once when the files are too large for one commit", {
  local_status_output()
  files = local_files(a.bin = raw(15e6), b.bin = raw(6e6))
  local_mock_repo()

  warnings = testthat::capture_warnings(
    cli::cli_fmt(repo_add_file(c("org/r1", "org/r2"), files))
  )
  expect_length(warnings, 1)
  expect_match(warnings, "total 21 MB")
  expect_no_warning(cli::cli_fmt(repo_add_file("org/r1", files[1])))
})

test_that("a commit that is created after a timeout is reported as added", {
  cur = NULL
  find = find_timed_out_commit
  local_mocked_bindings(
    github_api_v4_graphql = function(...) stop(rlang::error_cnd("ghclass_graphql_timeout")),
    github_api_branch_get_ref = function(...) cur,
    find_timed_out_commit = function(...) find(..., tries = 2, wait = 0)
  )
  commit = function() github_api_commit_files("org/r1", "main", "head", "a", list(raw()), "Title\n\nBody")

  cur = list(
    sha = "new", html_url = "url", commit = list(message = "Title\n\nBody"),
    parents = list(list(sha = "head"))
  )
  expect_equal(commit(), list(oid = "new", url = "url"))

  cur[["commit"]][["message"]] = "Someone else's commit"
  expect_error(commit(), "timed out")

  cur = list(sha = "head", commit = list(message = "Title"), parents = list(list(sha = "old")))
  expect_error(commit(), "timed out")
})
