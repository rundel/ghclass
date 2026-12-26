test_that("patterns apply to directory names, not to the full path", {
  root = withr::local_tempdir("hw1-")
  # the parent directory matches the pattern too
  repos = file.path(root, "hw1-repos")
  for (r in c("hw1-alice", "hw1-bob"))
    dir.create(file.path(repos, r), recursive = TRUE)

  suppressMessages(local_repo_rename(repos, "hw1-(.*)", "\\1"))
  expect_setequal(list.files(repos), c("alice", "bob"))

  suppressMessages(local_repo_rename(repos, "^a", "x"))
  expect_setequal(list.files(repos), c("xlice", "bob"))
})
