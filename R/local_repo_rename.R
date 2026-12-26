#' @title Rename local directories using a vector of patterns and replacements.
#'
#' @description  This function is meant to help with renaming local student repos to include
#' something more useful like `Last, First name` or a unique identifier
#' for the purposes of ordering repository folders.
#'
#' @param repo_dir Character. A single directory containing one or more repos.
#' @param pattern Character. One or more regexp patterns to match to directory names.
#' @param replacement Character.  One or more text strings containing the replacement value for matched patterns.
#'
#' @return Returns a character vector of the new repo directory paths, or `NA` if the rename
#' failed.
#'
#' @examples
#' \dontrun{
#' # Prefix each cloned repo directory with a roster identifier
#' local_repo_rename(
#'   "/path/to/cloned/repos",
#'   pattern = "hw1-(.*)",
#'   replacement = "\\1"
#' )
#' }
#'
#' @export
#'
local_repo_rename = function(repo_dir, pattern, replacement) {
  arg_is_chr_scalar(repo_dir)
  arg_is_chr(pattern, replacement)

  # If there isn't a regex group, add one for the whole pattern
  if (!any(grepl(pattern = "\\(.*\\)", x = pattern))) {
    pattern = paste0("(", pattern, ")")
  }

  repos = repo_dir_helper(repo_dir)
  cur_repos = repos

  # match directory names only, the rest of the path stays as it is
  old_names = fs::path_file(cur_repos)
  new_names = old_names
  for(i in seq_along(pattern)) {
    new_names = sub(pattern[i], replacement[i], new_names)
  }

  sub = new_names != old_names
  repos = fs::path(fs::path_dir(cur_repos), new_names)

  res = status_scope(
    "Renaming repos", sum(sub),
    done = "Renamed {n_ok} of {total} repo{?s}",
    purrr::map2_chr(
      cur_repos[sub], repos[sub],
      function(cur, new) {
        res = purrr::safely(fs::file_move)(cur, new)

        status_msg(
          res,
          "Renamed {.val {fs::path_file(cur)}} to {.val {fs::path_file(new)}}.",
          "Failed to rename {.val {fs::path_file(cur)}} to {.val {fs::path_file(new)}}."
        )

        ifelse(succeeded(res), new, NA)
      }
    )
  )

  invisible(res)
}
