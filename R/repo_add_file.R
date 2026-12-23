#' @rdname ghclass-internal
#' @export
read_bin_file = function(x) {
  f = file(x, "rb")
  size = file.size(x)
  raw = readBin(f, "raw", size)
  close(f)

  raw
}


#' @rdname repo_file
#'
#' @param file Character. Local file path(s) of file or files to be added.
#' @param repo_folder Character. Name of folder on repository to save the file(s) to. If the folder does not exist on the repository, it will be created.
#' @param preserve_path Logical. Should the local relative path be preserved. Default `FALSE`.
#' @param overwrite Logical. Should existing file or files with same name be overwritten. Default `FALSE`.
#'
#' @export
#'
repo_add_file = function(repo, file, message = NULL, repo_folder = NULL, branch = NULL,
                         preserve_path = FALSE, overwrite = FALSE) {

  arg_is_chr(repo, file)
  arg_is_chr(branch, allow_null=TRUE)
  arg_is_chr_scalar(repo_folder, message, allow_null = TRUE)
  arg_is_lgl_scalar(preserve_path, overwrite)

  missing_files = file[!fs::file_exists(file)]
  if (length(missing_files) != 0)
    cli_stop("Unable to locate the following file{?s}: {.val {missing_files}}")

  gh_path = if (preserve_path) file else fs::path_file(file)
  if (!is.null(repo_folder))
    gh_path = fs::path(repo_folder, gh_path)
  gh_path = as.character(fs::path_norm(gh_path))

  dup_paths = unique(gh_path[duplicated(gh_path)])
  if (length(dup_paths) != 0)
    cli_stop("Multiple files would be added to the same path in the repository: {.val {dup_paths}}")

  # In testing GitHub timed out on commits of 25 MB and rejected those of 40 MB
  size = sum(file.size(file))
  if (length(file) > 1 && size > 20e6) {
    cli::cli_warn(c(
      "The files total {round(size / 1e6)} MB, GitHub may time out or reject commits larger than about 20 MB.",
      "i" = "Consider adding the largest files separately."
    ))
  }

  if (is.null(branch))
    branch = list(NULL)

  d = tibble::tibble(repo = repo, branch = branch)

  res = status_scope(
    "Adding files", nrow(d) * length(file),
    done = "Added {n_ok} of {total} file{?s}",
    purrr::pmap(
      d,
      function(repo, branch) {
        res = add_files(repo, gh_path, file, message, branch, overwrite)

        purrr::map2(
          res, gh_path,
          function(res, gh_path) {
            status_msg(
              res,
              "Added file {.val {gh_path}} to repo {.val {repo}}.",
              "Failed to add file {.val {gh_path}} to repo {.val {repo}}."
            )
          }
        )
      }
    )
  )

  invisible(res)
}

# Returns a purrr::safely() style result for each file, files that are committed
# together share the result of their commit
add_files = function(repo, path, file, message, branch, overwrite) {
  exists_result = failed_result("File already exists, re-run with overwrite = TRUE to replace it.")

  if (length(file) == 1) {
    if (!overwrite && file_exists(repo, path, branch))
      return(list(exists_result))

    return(list(
      repo_put_file(repo, path, read_bin_file(file), message, branch, verbose = FALSE)
    ))
  }

  res = rep(list(exists_result), length(file))

  head = purrr::safely(repo_head)(repo, branch)
  if (failed(head)) {
    res[] = list(head)
    return(res)
  }
  head = result(head)

  # An empty repo has no commit to build on, so its first file has to be added separately
  if (is.null(head[["sha"]])) {
    res[[1]] = repo_put_file(repo, path[1], read_bin_file(file[1]), message, branch, verbose = FALSE)
    if (failed(res[[1]])) {
      res[] = res[1]
      return(res)
    }
    head[["sha"]] = result(res[[1]])[["commit"]][["sha"]]
    add = seq_along(file) > 1
  } else if (overwrite) {
    add = rep(TRUE, length(file))
  } else {
    # Checking the commit being built on ensures that a file added in the meantime
    # causes the commit to be rejected rather than being overwritten
    tree = purrr::safely(github_api_repo_tree)(repo, head[["sha"]])
    if (failed(tree)) {
      res[] = list(tree)
      return(res)
    }
    add = !path %in% purrr::map_chr(result(tree)[["tree"]], "path")
  }

  if (!any(add))
    return(res)

  if (is.null(message)) {
    message = if (sum(add) == 1) paste("Adding file", path[add]) else paste("Adding", sum(add), "files")
  }

  res[add] = list(
    purrr::safely(github_api_commit_files)(
      repo, head[["branch"]], head[["sha"]], path[add], purrr::map(file[add], read_bin_file), message
    )
  )

  res
}

# The sha is NULL if the repo is empty
repo_head = function(repo, branch = NULL) {
  if (is.null(branch))
    branch = github_api_repo(repo)[["default_branch"]]

  sha = tryCatch(
    github_api_branch_get_ref(repo, branch)[["sha"]],
    http_error_409 = function(e) NULL
  )

  list(branch = branch, sha = sha)
}

github_api_commit_files = function(repo, branch, head, path, content, message) {
  query = "
    mutation($input: CreateCommitOnBranchInput!) {
      createCommitOnBranch(input: $input) {
        commit { oid url }
      }
    }
  "

  additions = purrr::map2(
    path, content,
    function(path, content) {
      # base64encode() returns character(0) for an empty file
      list(path = path, contents = paste(base64enc::base64encode(content), collapse = ""))
    }
  )

  input = list(
    branch = list(repositoryNameWithOwner = repo, branchName = branch),
    expectedHeadOid = head,
    message = list(
      headline = sub("\n.*", "", message),
      body = if (grepl("\n", message)) sub("^[^\n]*\n+", "", message) else ""
    ),
    fileChanges = list(additions = additions)
  )

  res = tryCatch(
    github_api_v4_graphql(query, variables = list(input = input)),
    ghclass_graphql_timeout = function(e) NULL
  )
  if (is.null(res))
    return(find_timed_out_commit(repo, branch, head, input[["message"]][["headline"]]))

  commit = res[["data"]][["createCommitOnBranch"]][["commit"]]

  # GitHub can respond to a rejected mutation with null data and no errors
  if (is.null(commit))
    stop("GitHub did not create the commit and gave no reason.", call. = FALSE)

  commit
}

# GitHub often finishes creating a large commit after the request has timed out
find_timed_out_commit = function(repo, branch, head, headline, tries = 6, wait = 5) {
  for (i in seq_len(tries)) {
    Sys.sleep(wait)
    cur = purrr::possibly(github_api_branch_get_ref, NULL)(repo, branch)

    if (identical(purrr::pluck(cur, "parents", 1, "sha"), head) &&
        identical(sub("\n.*", "", cur[["commit"]][["message"]]), headline))
      return(list(oid = cur[["sha"]], url = cur[["html_url"]]))
  }

  stop(
    "GitHub timed out and the commit was not found, it may be too large. ",
    "Check the repo before trying again.",
    call. = FALSE
  )
}
