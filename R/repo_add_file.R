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

  dirs = file[fs::is_dir(file)]
  if (length(dirs) != 0)
    cli_stop("Only files can be added, the following {?is a/are} director{?y/ies}: {.val {dirs}}")

  if (length(file) == 0)
    return(invisible(list()))

  gh_path = repo_file_path(file, repo_folder, preserve_path)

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
          rlang::set_names(res, names(file)), gh_path,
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

repo_file_path = function(file, repo_folder, preserve_path) {
  path = fs::path_norm(if (preserve_path) file else fs::path_file(file))
  folder = if (is.null(repo_folder)) "." else sub("^/+", "", repo_folder)
  if (folder == "")
    folder = "."

  outside = c(
    file[fs::is_absolute_path(path) | grepl("^\\.\\.(/|$)", path)],
    repo_folder[fs::is_absolute_path(folder) | grepl("^\\.\\.(/|$)", fs::path_norm(folder))]
  )
  if (length(outside) != 0)
    cli_stop("The following {?is/are} not a relative path within the repository: {.val {outside}}")

  as.character(fs::path_norm(fs::path(folder, path)))
}

# A create-only PUT must omit the SHA even if the file appeared after preflight.
add_one_file = function(repo, path, file, message, branch, overwrite) {
  content = read_bin_file(file)
  if (overwrite)
    return(repo_put_file(repo, path, content, message, branch, verbose = FALSE))

  if (is.null(message))
    message = paste("Adding file", path)
  purrr::safely(github_api_repo_put_file)(repo, path, content, message, branch)
}

# Returns a purrr::safely() style result for each file, files that are committed
# together share the result of their commit
add_files = function(repo, path, file, message, branch, overwrite) {
  if (length(file) == 1) {
    res = if (!overwrite) path_conflicts(repo, branch, path, overwrite)
    if (!is.null(res[[1]]))
      return(res)

    return(list(add_one_file(repo, path, file, message, branch, overwrite)))
  }

  res = vector("list", length(file))

  head = purrr::safely(repo_head)(repo, branch)
  if (failed(head)) {
    res[] = list(head)
    return(res)
  }
  head = result(head)

  # An empty repo has no commit to build on, so its first file has to be added separately
  if (is.null(head[["sha"]])) {
    res[[1]] = add_one_file(
      head[["repo"]], path[1], file[1], message, head[["branch"]], overwrite
    )
    if (failed(res[[1]])) {
      res[] = res[1]
      return(res)
    }
    head[["sha"]] = result(res[[1]])[["commit"]][["sha"]]
  } else {
    # Checking the commit being built on ensures that a file added in the meantime
    # causes the commit to be rejected rather than being overwritten
    res = path_conflicts(head[["repo"]], head[["sha"]], path, overwrite, known_head = TRUE)
  }

  add = purrr::map_lgl(res, is.null)
  if (!any(add))
    return(res)

  if (is.null(message)) {
    message = if (sum(add) == 1) paste("Adding file", path[add]) else paste("Adding", sum(add), "files")
  }

  res[add] = list(
    purrr::safely(github_api_commit_files)(
      head[["repo"]], head[["branch"]], head[["sha"]],
      path[add], purrr::map(file[add], read_bin_file), message
    )
  )

  res
}

file_exists_result = function() {
  failed_result("File already exists, re-run with overwrite = TRUE to replace it.")
}

# Returns a failed result for each path that cannot be added and NULL for the rest
path_conflicts = function(repo, sha, path, overwrite, known_head = FALSE) {
  tree = purrr::safely(github_api_repo_tree)(repo, sha)
  if (inherits(error(tree), c("http_error_404", "http_error_409"))) {
    # A create-only PUT is safe without a tree. For a mutation on an existing
    # commit, verify that the tree really is empty before assuming no conflicts.
    if (!known_head || overwrite)
      return(vector("list", length(path)))

    details = purrr::safely(github_api_commit_details)(repo, sha)
    if (failed(details))
      return(rep(list(details), length(path)))
    empty_tree = "4b825dc642cb6eb9a060e54bf8d69288fbee4904"
    if (identical(purrr::pluck(result(details), "commit", "tree", "sha"), empty_tree))
      return(vector("list", length(path)))
  }
  if (failed(tree))
    return(rep(list(tree), length(path)))

  if (!overwrite && isTRUE(result(tree)[["truncated"]])) {
    res = failed_result(
      "The repo has too many files to check which already exist, use overwrite = TRUE to add files anyway."
    )
    return(rep(list(res), length(path)))
  }

  entries = result(tree)[["tree"]]
  cur_path = purrr::map_chr(entries, "path")
  is_dir = purrr::map_chr(entries, "type") == "tree"

  purrr::map(
    path,
    function(path) {
      parts = strsplit(path, "/", fixed = TRUE)[[1]]
      parents = purrr::accumulate(parts, paste, sep = "/")[-length(parts)]

      if (path %in% cur_path[is_dir])
        failed_result("A directory with this path already exists.")
      else if (any(parents %in% cur_path[!is_dir]))
        failed_result("A file exists where a directory is needed.")
      else if (!overwrite && path %in% cur_path)
        file_exists_result()
    }
  )
}

github_api_branch_ref = function(repo, branch) {
  ghclass_api_v3_req(
    endpoint = "GET /repos/:owner/:repo/git/ref/:ref",
    owner = get_repo_owner(repo),
    repo = get_repo_name(repo),
    ref = paste0("heads/", branch)
  )
}

# The sha is NULL if the repo is empty
repo_head = function(repo, branch = NULL) {
  info = github_api_repo(repo)
  if (isTRUE(info[["archived"]]))
    stop("Repository is archived and is read-only.", call. = FALSE)

  # The GraphQL API does not follow redirects from a repo's previous name
  repo = info[["full_name"]]
  branch = if (is.null(branch)) info[["default_branch"]] else sub("^refs/heads/", "", branch)

  sha = tryCatch(
    github_api_branch_ref(repo, branch)[["object"]][["sha"]],
    http_error_409 = function(e) NULL,
    http_error_404 = function(e) stop("Branch ", branch, " does not exist.", call. = FALSE)
  )

  list(repo = repo, branch = branch, sha = sha)
}

github_api_commit_files = function(repo, branch, head, path, content, message) {
  query = "
    mutation($input: CreateCommitOnBranchInput!) {
      createCommitOnBranch(input: $input) {
        commit { oid url }
      }
    }
  "

  # Using the separate body field would change the blank lines in the message
  input = list(
    branch = list(repositoryNameWithOwner = repo, branchName = branch),
    expectedHeadOid = head,
    message = list(headline = message),
    fileChanges = list(
      additions = purrr::map2(path, content, ~list(path = .x, contents = encode_content(.y)))
    )
  )

  res = tryCatch(
    github_api_v4_graphql(query, variables = list(input = input)),
    ghclass_graphql_timeout = function(e) NULL,
    ghclass_graphql_invalid_response = function(e) NULL
  )
  if (is.null(res))
    return(find_timed_out_commit(repo, branch, head, path, content, message))

  commit = res[["data"]][["createCommitOnBranch"]][["commit"]]

  # GitHub can respond to a rejected mutation with null data and no errors
  if (is.null(commit))
    stop("GitHub did not create the commit and gave no reason.", call. = FALSE)

  commit
}

github_api_recent_commits = function(repo, branch) {
  ghclass_api_v3_req(
    endpoint = "GET /repos/:owner/:repo/commits",
    owner = get_repo_owner(repo),
    repo = get_repo_name(repo),
    sha = branch,
    limit = 30
  )
}

github_api_commit_details = function(repo, sha) {
  ghclass_api_v3_req(
    endpoint = "GET /repos/:owner/:repo/commits/:ref",
    owner = get_repo_owner(repo),
    repo = get_repo_name(repo),
    ref = sha,
    # gh also applies the limit to the fields of the commit, so it cannot be small
    limit = 100
  )
}

# Git blob IDs include the object type and byte count before the raw content.
blob_sha = function(content) {
  header = c(charToRaw(paste("blob", length(content))), as.raw(0))
  as.character(openssl::sha1(c(header, content)))
}

# GitHub often finishes creating a large commit after the request has timed out
find_timed_out_commit = function(repo, branch, head, path, content, message, tries = 6, wait = 5) {
  expected = purrr::map_chr(content, blob_sha)

  # GitHub trims the message
  squish = function(x) gsub("\\s+", " ", trimws(x))

  is_match = function(commit) {
    if (!identical(purrr::pluck(commit, "parents", 1, "sha"), head) ||
        !identical(squish(commit[["commit"]][["message"]]), squish(message)))
      return(FALSE)

    # The diff omits unchanged files. Check each blob in the candidate tree.
    tree = github_api_repo_tree(repo, commit[["sha"]])[["tree"]]
    idx = match(path, purrr::map_chr(tree, "path"))
    if (anyNA(idx))
      return(FALSE)

    all(purrr::map_chr(tree[idx], "type") == "blob") &&
      all(purrr::map_chr(tree[idx], "sha") == expected)
  }

  for (i in seq_len(tries)) {
    Sys.sleep(wait)
    commit = tryCatch(
      purrr::detect(github_api_recent_commits(repo, branch), is_match),
      error = function(e) {
        if (is_rate_limit_error(e))
          stop(e)
        NULL
      }
    )

    if (!is.null(commit))
      return(list(oid = commit[["sha"]], url = commit[["html_url"]]))
  }

  stop(
    "GitHub did not respond in time and the commit was not found, it may be too large. ",
    "Check the repo before trying again.",
    call. = FALSE
  )
}
