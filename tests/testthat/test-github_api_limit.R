test_that("the API result limit does not truncate single objects", {
  withr::local_options(ghclass.api.limit = 1L)
  local_mocked_bindings(github_get_token = function(...) "")

  # Mock below gh so that its handling of the limit still runs
  local_mocked_bindings(
    req_perform = function(req, ...) {
      httr2::response(
        200, headers = list(`content-type` = "application/json"),
        body = charToRaw('{"id":1,"name":"x","sha":"abc"}')
      )
    },
    .package = "httr2"
  )

  requests = list(
    action_runtime = function() github_api_action_run_usage("org/r1", 1),
    branch = function() github_api_branch_get_ref("org/r1", "main"),
    whoami = function() github_api_whoami(),
    workflow_permissions = function() github_api_org_workflow_permissions("org"),
    org = function() github_api_org("org"),
    org_exists = function() github_api_get_org("org"),
    pages = function() github_api_pages("org/r1"),
    readme = function() github_api_repo_get_readme("org/r1"),
    user = function() github_api_get_user("user")
  )

  for (name in names(requests))
    expect_named(requests[[name]](), c("id", "name", "sha"), label = name)
})
