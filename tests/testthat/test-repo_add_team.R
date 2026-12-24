test_that("repo_add_team() grants access for each given repo and team pair", {
  granted = character()
  local_mocked_bindings(
    github_api_team_add = function(org, team_slug, repo, permission) {
      granted <<- c(granted, paste(repo, team_slug))
      list()
    }
  )
  add = function(repo, team) {
    granted <<- character()
    suppressMessages(repo_add_team(repo, team, team_type = "slug"))
    granted
  }

  expect_equal(
    add(c("org/hw1", "org/hw2", "org/hw1", "org/hw1"), c("alpha", "alpha", "beta", "beta")),
    c("org/hw1 alpha", "org/hw2 alpha", "org/hw1 beta")
  )
  expect_equal(
    add(c("org/hw1", "org/hw1", "org/hw2"), c("alpha", "beta", "gamma")),
    c("org/hw1 alpha", "org/hw1 beta", "org/hw2 gamma")
  )

  # Repeated values are dropped if the lengths differ
  expect_equal(
    add(c("org/hw1", "org/hw2"), c("alpha", "alpha", "beta")),
    c("org/hw1 alpha", "org/hw2 beta")
  )
})
