local_files = function(..., .local_envir = parent.frame()) {
  withr::local_dir(withr::local_tempdir(.local_envir = .local_envir), .local_envir = .local_envir)
  contents = list(...)
  for (name in names(contents)) {
    fs::dir_create(fs::path_dir(name))
    writeBin(contents[[name]], name)
  }
  names(contents)
}

abc_files = function(.local_envir = parent.frame()) {
  local_files(
    a.txt = charToRaw("a"), b.txt = charToRaw("b"), c.txt = charToRaw("c"),
    .local_envir = .local_envir
  )
}

api_abort = function(status) {
  stop(structure(
    class = c("github_error", paste0("http_error_", status), "error", "condition"),
    list(message = paste("api", status))
  ))
}

entry = function(path, type = "blob") list(path = path, type = type)

# Mocks only the requests, a number in place of a response gives an error with that status
local_mock_github = function(repo = list(), ref = "head", tree = list(), truncated = FALSE, put = NULL,
                             commit = NULL, commits = list(), details = list(), .env = parent.frame()) {
  log = new.env()
  log[["requests"]] = character()
  log[["inputs"]] = list()
  log[["puts"]] = list()

  respond = function(x, value) if (is.numeric(x)) api_abort(x) else value

  local_mocked_bindings(
    github_get_token = function() "token",
    ghclass_api_v3_req = function(endpoint, ...) {
      args = list(...)
      log[["requests"]] = c(log[["requests"]], endpoint)
      name = paste0(args[["owner"]], "/", args[["repo"]])

      if (endpoint == "GET /repos/:owner/:repo") {
        utils::modifyList(list(full_name = name, default_branch = "main", archived = FALSE), repo)
      } else if (grepl("/git/ref/", endpoint)) {
        log[["ref"]] = args[["ref"]]
        respond(ref, list(object = list(sha = ref)))
      } else if (grepl("/git/trees/", endpoint)) {
        log[["tree"]] = args[["sha"]]
        respond(tree, list(tree = tree, truncated = truncated))
      } else if (grepl("/contents/", endpoint) && grepl("^GET", endpoint)) {
        api_abort(404)
      } else if (grepl("^PUT", endpoint)) {
        log[["puts"]] = c(log[["puts"]], list(c(args, repo_name = name)))
        respond(put, list(commit = list(sha = "first")))
      } else if (grepl("/commits$", endpoint)) {
        log[["commits_branch"]] = args[["sha"]]
        respond(commits, commits)
      } else if (grepl("/commits/:ref$", endpoint)) {
        respond(details, details)
      } else {
        stop("Unexpected request ", endpoint)
      }
    },
    .env = .env
  )

  local_mocked_bindings(
    POST = function(url, ..., body) {
      log[["query"]] = body[["query"]]
      log[["inputs"]] = c(log[["inputs"]], list(body[["variables"]][["input"]]))
      res = if (is.null(commit)) list() else commit(body[["variables"]][["input"]])
      structure(
        list(
          status_code = if (is.null(res[["status"]])) 200L else res[["status"]],
          headers = res[["headers"]], res = res[["content"]]
        ),
        class = "response"
      )
    },
    content = function(x, ...) {
      if (is.null(x[["res"]]))
        list(data = list(createCommitOnBranch = list(commit = list(oid = "new", url = "url"))))
      else
        x[["res"]]
    },
    .package = "httr", .env = .env
  )

  log
}

run_add = function(...) {
  res = NULL
  out = cli::cli_fmt({ res = repo_add_file(...) })
  list(res = res, out = out)
}

paths = function(input) purrr::map_chr(input[["fileChanges"]][["additions"]], "path")
contents = function(input) purrr::map_chr(input[["fileChanges"]][["additions"]], "contents")
messages = function(res) purrr::map_chr(res, ~conditionMessage(error(.x)))

test_that("multiple files are added in one commit per repo", {
  local_status_output()
  files = local_files(a.txt = charToRaw("a"), b.bin = as.raw(c(0, 255)), empty = raw())
  log = local_mock_github()

  x = run_add(c("org/r1", "org/r2"), files, repo_folder = "d")

  expect_length(log[["inputs"]], 2)
  expect_length(log[["puts"]], 0)
  expect_match(log[["query"]], "mutation($input: CreateCommitOnBranchInput!)", fixed = TRUE)
  expect_match(log[["query"]], "createCommitOnBranch(input: $input)", fixed = TRUE)

  input = log[["inputs"]][[1]]
  expect_equal(input[["branch"]], list(repositoryNameWithOwner = "org/r1", branchName = "main"))
  expect_equal(input[["expectedHeadOid"]], "head")
  expect_equal(input[["message"]], list(headline = "Adding 3 files"))
  expect_equal(paths(input), c("d/a.txt", "d/b.bin", "d/empty"))
  expect_equal(contents(input), c("YQ==", "AP8=", ""))
  expect_equal(log[["inputs"]][[2]][["branch"]][["repositoryNameWithOwner"]], "org/r2")

  expect_equal(log[["ref"]], "heads/main")
  expect_equal(log[["tree"]], "head")
  expect_length(x[["out"]], 6)
  expect_equal(lengths(x[["res"]]), c(3, 3))
  expect_equal(result(x[["res"]][[1]][[1]])[["oid"]], "new")
})

test_that("branch and message are used for the commit", {
  local_status_output()
  files = abc_files()
  log = local_mock_github()

  run_add("org/r1", files, branch = "a/b", message = "Title\n- one\n\n- two")
  expect_equal(log[["ref"]], "heads/a/b")
  expect_equal(log[["inputs"]][[1]][["branch"]][["branchName"]], "a/b")
  expect_equal(log[["inputs"]][[1]][["message"]], list(headline = "Title\n- one\n\n- two"))

  run_add("org/r1", files, branch = "refs/heads/dev")
  expect_equal(log[["ref"]], "heads/dev")
  expect_equal(log[["inputs"]][[2]][["branch"]][["branchName"]], "dev")
})

test_that("a renamed repo is committed to using its current name", {
  local_status_output()
  files = abc_files()
  log = local_mock_github(repo = list(full_name = "org/new"))
  run_add("org/old", files)
  expect_equal(log[["inputs"]][[1]][["branch"]][["repositoryNameWithOwner"]], "org/new")
})

test_that("a single file is added using the contents API", {
  local_status_output()
  files = local_files(a.txt = charToRaw("a"), empty = raw())
  log = local_mock_github(tree = list(entry("a.txt")))

  x = run_add("org/r1", files[1])
  expect_match(messages(x[["res"]][[1]]), "File already exists")
  expect_length(log[["puts"]], 0)

  # Capturing output with cli_fmt() would also capture the default message
  suppressMessages({
    repo_add_file("org/r1", files[1], overwrite = TRUE)
    repo_add_file("org/r1", files[2])
  })
  expect_length(log[["inputs"]], 0)
  expect_equal(purrr::map_chr(log[["puts"]], "path"), c("a.txt", "empty"))
  expect_equal(purrr::map_chr(log[["puts"]], "content"), c("YQ==", ""))
  expect_equal(log[["puts"]][[1]][["message"]], "Adding file a.txt")
})

test_that("existing files are only replaced when overwrite = TRUE", {
  local_status_output()
  files = abc_files()
  log = local_mock_github(tree = list(entry("b.txt")))

  x = with_progress(run_add("org/r1", files))
  expect_equal(paths(log[["inputs"]][[1]]), c("a.txt", "c.txt"))
  expect_equal(contents(log[["inputs"]][[1]]), c("YQ==", "Yw=="))
  expect_equal(log[["inputs"]][[1]][["message"]][["headline"]], "Adding 2 files")
  expect_equal(purrr::map_lgl(x[["res"]][[1]], failed), c(FALSE, TRUE, FALSE))
  expect_equal(x[["out"]][1], "x Failed to add file \"b.txt\" to repo \"org/r1\".")
  expect_equal(x[["out"]][length(x[["out"]])], "x Added 2 of 3 files, 1 failed")

  run_add("org/r1", files[1:2])
  expect_equal(log[["inputs"]][[2]][["message"]][["headline"]], "Adding file a.txt")

  run_add("org/r1", files, overwrite = TRUE)
  expect_equal(paths(log[["inputs"]][[3]]), files)

  log = local_mock_github(tree = purrr::map(files, entry))
  x = run_add("org/r1", files)
  expect_length(log[["inputs"]], 0)
  expect_match(messages(x[["res"]][[1]]), "File already exists")
})

test_that("files that conflict with a directory or file do not stop the others", {
  local_status_output()
  files = local_files("a.txt" = charToRaw("a"), "b/c/d.txt" = charToRaw("b"), "e.txt" = charToRaw("c"))
  log = local_mock_github(tree = list(entry("a.txt", "tree"), entry("b")))

  x = run_add("org/r1", files, preserve_path = TRUE, overwrite = TRUE)
  expect_equal(paths(log[["inputs"]][[1]]), "e.txt")
  expect_match(conditionMessage(error(x[["res"]][[1]][[1]])), "directory with this path")
  expect_match(conditionMessage(error(x[["res"]][[1]][[2]])), "file exists where a directory")
})

test_that("existing files are not overwritten when they cannot all be listed", {
  local_status_output()
  files = abc_files()
  log = local_mock_github(truncated = TRUE)

  expect_match(messages(run_add("org/r1", files)[["res"]][[1]]), "too many files")
  expect_match(messages(run_add("org/r1", files[1])[["res"]][[1]]), "too many files")
  expect_length(log[["inputs"]], 0)
  expect_length(log[["puts"]], 0)

  run_add("org/r1", files, overwrite = TRUE)
  expect_length(log[["inputs"]], 1)
})

test_that("the API result limit does not truncate individual objects during uploads", {
  withr::local_options(ghclass.api.limit = 1L)
  local_mocked_bindings(github_get_token = function(...) "")

  # Mock below gh so that its pagination and response handling still run.
  mock = function(req, ...) {
    path = httr2::url_parse(req[["url"]])[["path"]]
    body = switch(
      basename(path),
      r1 = '{"id":1,"full_name":"org/r1","default_branch":"main"}',
      main = '{"ref":"refs/heads/main","object":{"sha":"abc"}}',
      abc = '{"sha":"abc","tree":[{"path":"a.txt","type":"blob"}],"truncated":false}',
      empty = '{"sha":"empty","commit":{"tree":{"sha":"tree-id"}}}',
      a.txt = '{"name":"a.txt","sha":"blob-id","content":"YQ=="}',
      stop("Unexpected request ", path)
    )
    httr2::response(200, headers = list(`content-type` = "application/json"), body = charToRaw(body))
  }
  local_mocked_bindings(req_perform = mock, .package = "httr2")

  expect_equal(repo_head("org/r1"), list(repo = "org/r1", branch = "main", sha = "abc"))
  conflicts = path_conflicts("org/r1", "abc", c("a.txt", "b.txt"), FALSE, known_head = TRUE)
  expect_match(conditionMessage(error(conflicts[[1]])), "File already exists")
  expect_null(conflicts[[2]])
  details = github_api_commit_details("org/r1", "empty")
  expect_equal(details[["commit"]][["tree"]][["sha"]], "tree-id")
  expect_equal(attr(repo_get_file("org/r1", "a.txt"), "sha"), "blob-id")
})

test_that("files can be added to a repo that has commits but no files", {
  local_status_output()
  files = abc_files()
  empty = list(commit = list(tree = list(sha = "4b825dc642cb6eb9a060e54bf8d69288fbee4904")))
  log = local_mock_github(tree = 404, details = empty)
  run_add("org/r1", files)
  expect_equal(paths(log[["inputs"]][[1]]), files)
})

test_that("the first file is added separately to an empty repo", {
  local_status_output()
  files = local_files(.gitkeep = raw(), b.txt = charToRaw("b"), c.txt = charToRaw("c"))
  log = local_mock_github(ref = 409)

  x = run_add("org/r1", files)
  expect_equal(purrr::map_chr(log[["puts"]], "path"), ".gitkeep")
  expect_equal(log[["puts"]][[1]][["content"]], "")
  expect_equal(paths(log[["inputs"]][[1]]), c("b.txt", "c.txt"))
  expect_equal(log[["inputs"]][[1]][["expectedHeadOid"]], "first")
  expect_true(all(purrr::map_lgl(x[["res"]][[1]], succeeded)))

  log = local_mock_github(ref = 409, put = 403)
  expect_equal(messages(run_add("org/r1", files)[["res"]][[1]]), rep("api 403", 3))
  expect_length(log[["inputs"]], 0)
})

test_that("failures before the commit are reported for every file", {
  local_status_output()
  files = abc_files()
  check = function(msg, ...) {
    log = local_mock_github(...)
    expect_equal(messages(run_add("org/r1", files, branch = "dev")[["res"]][[1]]), rep(msg, 3))
    expect_length(log[["inputs"]], 0)
  }

  check("Branch dev does not exist.", ref = 404)
  check("Repository is archived and is read-only.", repo = list(archived = TRUE))
  check("api 500", ref = 500)
  check("api 500", tree = 500)
  check("api 404", tree = 404, details = list(commit = list(tree = list(sha = "nonempty"))))
  check("api 409", tree = 409)
  check("api 500", tree = 404, details = 500)
})

test_that("a rejected commit only affects its own repo", {
  local_status_output()
  files = abc_files()
  local_mock_github(commit = function(input) {
    if (input[["branch"]][["repositoryNameWithOwner"]] == "org/r1")
      list(content = list(errors = list(list(message = "Expected branch to point to {x}"))))
  })

  x = with_progress(run_add(c("org/r1", "org/r2"), files))
  expect_equal(messages(x[["res"]][[1]]), rep("Expected branch to point to {x}", 3))
  expect_true(all(purrr::map_lgl(x[["res"]][[2]], succeeded)))
  expect_equal(x[["out"]][length(x[["out"]])], "x Added 3 of 6 files, 3 failed")

  local_mock_github(commit = function(input) list(content = list(data = NULL)))
  expect_match(messages(run_add("org/r1", files)[["res"]][[1]]), "did not create the commit")
})

test_that("a rate limited commit stops the remaining repos", {
  local_status_output()
  files = abc_files()
  local_mocked_bindings(Sys.sleep = function(...) NULL, .package = "base")
  log = local_mock_github(commit = function(input) {
    list(status = 403L, content = list(message = "You have exceeded a secondary rate limit"))
  })

  expect_error(run_add(c("org/r1", "org/r2"), files), class = "ghclass_rate_limit_error")
  expect_equal(unique(purrr::map_chr(log[["inputs"]], ~.x[["branch"]][["repositoryNameWithOwner"]])), "org/r1")
})

test_that("invalid files are rejected before any request", {
  files = local_files("x/a.txt" = charToRaw("a"), "y/a.txt" = charToRaw("b"))
  log = local_mock_github()

  expect_error(repo_add_file("org/r1", files), "same path")
  expect_error(repo_add_file("org/r1", c(files[1], "y")), "Only files can be added")
  expect_error(repo_add_file("org/r1", fs::path_abs(files), preserve_path = TRUE), "not a relative path")
  expect_error(repo_add_file("org/r1", files[1], repo_folder = "../b"), "not a relative path")
  withr::with_dir("x", expect_error(
    repo_add_file("org/r1", c("a.txt", "../y/a.txt"), repo_folder = "b", preserve_path = TRUE),
    "not a relative path"
  ))
  for (folder in c("C:/foo", "~/foo", "a/../../foo"))
    expect_error(repo_add_file("org/r1", files[1], repo_folder = folder), "not a relative path")
  expect_equal(repo_add_file(c("org/r1", "org/r2"), character()), list())
  expect_length(log[["requests"]], 0)
})

test_that("paths in the repo are normalized and results keep the names of the files", {
  local_status_output()
  files = local_files("x/a.txt" = charToRaw("a"), "y/a.txt" = charToRaw("b"))
  log = local_mock_github()

  x = run_add("org/r1", c(one = "./x/a.txt", two = "y/a.txt"), repo_folder = "/b/", preserve_path = TRUE)
  expect_equal(paths(log[["inputs"]][[1]]), c("b/x/a.txt", "b/y/a.txt"))
  expect_named(x[["res"]][[1]], c("one", "two"))
  for (folder in c("assignments/..", "a/b/../..", "/", ""))
    expect_equal(repo_file_path(files, folder, TRUE), files)
})

test_that("a warning is given once when the files are too large for one commit", {
  local_status_output()
  files = local_files(a.bin = raw(21e6), b.bin = raw(1), c.bin = raw(19e6))
  local_mock_github()

  warnings = testthat::capture_warnings(run_add(c("org/r1", "org/r2"), files[1:2]))
  expect_length(warnings, 1)
  expect_match(warnings, "total 21 MB")
  expect_no_warning(run_add("org/r1", files[1]))
  expect_no_warning(run_add("org/r1", files[2:3]))
})

test_that("a commit that is created after a timeout is found", {
  sleeps = 0
  local_mocked_bindings(Sys.sleep = function(...) sleeps <<- sleeps + 1, .package = "base")

  ours = list(
    sha = "ours", html_url = "url", commit = list(message = "Title\n\nBody"),
    parents = list(list(sha = "head"))
  )
  later = list(sha = "later", commit = list(message = "Other"), parents = list(list(sha = "ours")))
  timeout = function(input) list(status = 504L, content = "")
  blobs = list(
    list(path = "b", type = "blob", sha = "e69de29bb2d1d6434b8b29ae775ad8c2e48c5391"),
    list(path = "a", type = "blob", sha = "2e65efe2a145dda7ee51d1741299f848e5bf752e")
  )
  add = function(commits, tree = blobs, commit = timeout, message = "Title\r\n\r\nBody ") {
    log <<- local_mock_github(
      commit = commit, commits = commits, tree = tree
    )
    github_api_commit_files("org/r1", "dev", "head", c("a", "b"), list(charToRaw("a"), raw()), message)
  }
  log = NULL

  expect_equal(add(list(later, ours)), list(oid = "ours", url = "url"))
  expect_equal(log[["commits_branch"]], "dev")
  expect_equal(log[["tree"]], "ours")
  expect_equal(sleeps, 1)

  for (commit in list(
    function(input) list(status = 502L, content = ""),
    function(input) stop("Empty reply from server"),
    function(input) list(content = "<html>gateway</html>"),
    function(input) list(content = list(errors = list(list(message = "This may be the result of a timeout"))))
  ))
    expect_equal(add(list(ours), commit = commit)[["oid"]], "ours")

  sleeps = 0
  expect_error(add(list(later)), "commit was not found")
  expect_equal(sleeps, 6)
  expect_error(add(list(ours), tree = list()), "commit was not found")
  expect_error(add(list(ours), tree = blobs[1]), "commit was not found")
  wrong = blobs
  wrong[[1]][["sha"]] = "other"
  expect_error(add(list(ours), tree = wrong), "commit was not found")
  expect_error(add(429), class = "http_error_429")
  expect_error(add(list(ours), tree = 429), class = "http_error_429")
  expect_error(add(list(ours), message = "Different"), "commit was not found")
  ours[["parents"]] = list(list(sha = "older"))
  expect_error(add(list(ours)), "commit was not found")
})

test_that("looking for a commit continues after a failed request", {
  tries = 0
  local_mocked_bindings(Sys.sleep = function(...) NULL, .package = "base")
  local_mocked_bindings(
    github_api_recent_commits = function(...) {
      tries <<- tries + 1
      if (tries == 1) stop("server error")
      list(list(sha = "ours", commit = list(message = "m"), parents = list(list(sha = "head"))))
    },
    github_api_repo_tree = function(...) list(tree = list(list(path = "a", type = "blob", sha = blob_sha(raw()))))
  )
  expect_equal(find_timed_out_commit("org/r1", "main", "head", "a", list(raw()), "m")[["oid"]], "ours")
})

test_that("github_api_v4_graphql() classifies errors and only retries rate limits", {
  local_mocked_bindings(Sys.sleep = function(...) NULL, .package = "base")
  run = function(status, content, headers = list()) {
    log = local_mock_github(commit = function(input) list(status = status, content = content, headers = headers))
    err = suppressMessages(tryCatch(github_api_v4_graphql("query"), error = identity))
    list(msg = conditionMessage(err), limited = is_rate_limit_error(err), n = length(log[["inputs"]]), err = err)
  }

  x = run(504L, "")
  expect_equal(x[["msg"]], "GitHub API v4 error code (504) - Gateway Timeout")
  expect_s3_class(x[["err"]], "ghclass_graphql_timeout")

  expect_equal(run(520L, "")[["msg"]], "GitHub API v4 error code (520) - Unknown error")

  x = run(403L, list(message = "Protected by {SAML}"))
  expect_equal(x[["msg"]], "GitHub API v4 error code (403) - Protected by {SAML}")
  expect_false(x[["limited"]])
  expect_equal(x[["n"]], 1)

  for (msg in c("a secondary rate limit", "triggered an abuse detection mechanism", "was submitted too quickly")) {
    x = run(403L, list(message = msg))
    expect_true(x[["limited"]])
    expect_equal(x[["n"]], 4)
  }

  x = run(200L, list(message = "You have exceeded a secondary rate limit"))
  expect_true(x[["limited"]])
  expect_equal(x[["n"]], 4)

  x = run(429L, "")
  expect_true(x[["limited"]])
  expect_match(x[["msg"]], "429.*Too Many Requests")

  x = run(403L, list(message = "API rate limit exceeded"), list(`x-ratelimit-remaining` = "0"))
  expect_equal(x[["n"]], 4)
  expect_false(x[["limited"]])
})

test_that("create-only uploads never adopt a concurrent writer's SHA", {
  local_status_output()
  files = abc_files()
  for (paths in list(files[1], files)) {
    log = local_mock_github(ref = 409, put = 422)
    x = run_add("org/r1", paths)
    expect_false(any(grepl("^GET .*/contents/", log[["requests"]])))
    expect_null(log[["puts"]][[1]][["sha"]])
    expect_length(log[["inputs"]], 0)
    expect_true(all(purrr::map_lgl(x[["res"]][[1]], failed)))
  }
})

test_that("malformed GraphQL responses do not report zero commits", {
  local_mock_github()
  local_mocked_bindings(content = function(...) stop("Invalid JSON"), .package = "httr")
  expect_error(github_api_v4_graphql("query"), class = "ghclass_graphql_invalid_response")
  expect_equal(repo_n_commits("org/r1", quiet = TRUE),
               tibble::tibble(repo = "org/r1", branch = NA_character_, n = NA_integer_))
})

test_that("rate limits while verifying a timeout stop the batch", {
  local_status_output()
  files = abc_files()
  local_mocked_bindings(Sys.sleep = function(...) NULL, .package = "base")
  log = local_mock_github(commit = function(input) list(status = 504L, content = ""), commits = 429)
  expect_error(run_add(c("org/r1", "org/r2"), files), class = "ghclass_rate_limit_error")
  expect_length(log[["inputs"]], 1)
  expect_equal(sum(grepl("/commits$", log[["requests"]])), 1)
})
