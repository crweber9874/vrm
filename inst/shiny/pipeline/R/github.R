# Minimal GitHub client for the pipeline: read a repo's files and push outputs
# as a single commit through the Git Data API (blobs -> tree -> commit -> ref).
# The token is passed in on every call and never stored, logged or exported.

gh_api <- "https://api.github.com"

gh_error_message <- function(resp) {
  msg <- tryCatch(httr2::resp_body_json(resp)$message, error = function(e) NULL)
  hint <- switch(as.character(httr2::resp_status(resp)),
    "401" = "The token was rejected. Check that it was copied in full and has not expired.",
    "403" = "The token lacks permission (it needs Contents: read and write on this repository), or the rate limit was reached.",
    "404" = "Not found. Check the owner/repo name, and that the token has access to this repository.",
    "409" = "The repository is empty. Add a README on GitHub first, then try again.",
    "422" = "GitHub rejected the update, usually because the branch changed during the sync. Try again.",
    NULL)
  paste(c(msg, hint), collapse = " ")
}

gh_request <- function(token, path, method = "GET", body = NULL, query = NULL) {
  req <- httr2::request(gh_api) |>
    httr2::req_url_path_append(path) |>
    httr2::req_headers(Accept = "application/vnd.github+json", `X-GitHub-Api-Version` = "2022-11-28") |>
    httr2::req_auth_bearer_token(token) |>
    httr2::req_user_agent("vrm-pipeline") |>
    httr2::req_method(method) |>
    httr2::req_error(body = gh_error_message)
  if (length(query)) req <- httr2::req_url_query(req, !!!query)
  if (!is.null(body)) req <- httr2::req_body_json(req, body, auto_unbox = TRUE)
  httr2::resp_body_json(httr2::req_perform(req), simplifyVector = FALSE)
}

# Accepts "owner/repo" or a github.com URL.
parse_repo <- function(x) {
  x <- sub("\\.git$", "", sub("/+$", "", trimws(x %||% "")))
  x <- sub("^(https?://)?(www\\.)?github\\.com/", "", x)
  parts <- strsplit(x, "/", fixed = TRUE)[[1]]
  ok <- length(parts) == 2 && all(grepl("^[A-Za-z0-9_.-]+$", parts))
  if (!ok) stop("Enter the repository as owner/repo, e.g. jdoe/thesis-analysis.", call. = FALSE)
  list(owner = parts[1], repo = parts[2], full = paste(parts, collapse = "/"))
}

repo_path <- function(r, ...) paste("repos", r$owner, r$repo, ..., sep = "/")

gh_connect <- function(token, repo) {
  r <- parse_repo(repo)
  info <- gh_request(token, repo_path(r))
  branches <- gh_request(token, repo_path(r, "branches"), query = list(per_page = 100))
  list(owner = r$owner, repo = r$repo, full = r$full, private = isTRUE(info$private),
       can_push = isTRUE(info$permissions$push), default_branch = info$default_branch,
       branches = vapply(branches, `[[`, "", "name"), url = info$html_url)
}

gh_head <- function(token, r, branch) {
  ref <- gh_request(token, repo_path(r, "git/ref/heads", branch))
  commit <- gh_request(token, repo_path(r, "git/commits", ref$object$sha))
  list(commit = ref$object$sha, tree = commit$tree$sha)
}

# All files on a branch: path, sha, size.
gh_tree <- function(token, r, tree_sha) {
  t <- gh_request(token, repo_path(r, "git/trees", tree_sha), query = list(recursive = 1))
  blobs <- Filter(function(e) identical(e$type, "blob"), t$tree)
  tibble::tibble(path = vapply(blobs, `[[`, "", "path"), sha = vapply(blobs, `[[`, "", "sha"),
                 size = vapply(blobs, function(e) as.numeric(e$size %||% NA), numeric(1)))
}

data_extensions <- c("csv", "tsv", "txt", "rds", "sav", "dta", "xlsx", "xls")

gh_download <- function(token, r, sha, dest) {
  b <- gh_request(token, repo_path(r, "git/blobs", sha))
  writeBin(jsonlite::base64_dec(gsub("\n", "", b$content)), dest)
  dest
}

# Git's own object id for a file, so unchanged files can be skipped and
# remote changes detected without downloading anything.
git_blob_sha <- function(file) {
  bytes <- readBin(file, "raw", file.info(file)$size)
  digest <- openssl::sha1(c(charToRaw(sprintf("blob %d", length(bytes))), as.raw(0), bytes))
  paste(sprintf("%02x", as.integer(digest)), collapse = "")
}

# files: named character vector, repo path -> local file.
# last_synced: named character vector, repo path -> blob sha this session last pushed.
# Returns a plan: which files are new, changed, unchanged, and in conflict.
gh_plan <- function(remote, files, last_synced = character(0)) {
  local_sha <- vapply(files, git_blob_sha, "")
  remote_sha <- stats::setNames(remote$sha, remote$path)[names(files)]
  ours <- last_synced[names(files)]
  status <- ifelse(is.na(remote_sha), "new",
            ifelse(remote_sha == local_sha, "unchanged",
            ifelse(!is.na(ours) & remote_sha == ours, "update", "conflict")))
  tibble::tibble(path = names(files), status = unname(status), local_sha = unname(local_sha))
}

gh_push <- function(token, r, branch, files, message, last_synced = character(0), overwrite = FALSE) {
  head <- gh_head(token, r, branch)
  plan <- gh_plan(gh_tree(token, r, head$tree), files, last_synced)
  if (!overwrite && any(plan$status == "conflict"))
    return(list(status = "conflict", plan = plan))
  todo <- plan[plan$status != "unchanged", ]
  if (!nrow(todo)) return(list(status = "unchanged", plan = plan))

  entries <- lapply(seq_len(nrow(todo)), function(i) {
    f <- files[[todo$path[i]]]
    blob <- gh_request(token, repo_path(r, "git/blobs"), "POST",
                       list(content = jsonlite::base64_enc(readBin(f, "raw", file.info(f)$size)),
                            encoding = "base64"))
    list(path = todo$path[i], mode = "100644", type = "blob", sha = blob$sha)
  })
  tree <- gh_request(token, repo_path(r, "git/trees"), "POST",
                     list(base_tree = head$tree, tree = entries))
  commit <- gh_request(token, repo_path(r, "git/commits"), "POST",
                       list(message = message, tree = tree$sha, parents = list(head$commit)))
  gh_request(token, repo_path(r, "git/refs/heads", branch), "PATCH",
             list(sha = commit$sha, force = FALSE))
  list(status = "pushed", plan = plan, commit = commit$sha,
       url = sprintf("https://github.com/%s/commit/%s", r$full, commit$sha),
       synced = stats::setNames(plan$local_sha, plan$path))
}

# README.md for GitHub: the report text with PNG figures, rendered by GitHub.
readme_markdown <- function(st, fig_files) {
  md <- report_markdown(st, fig_files)
  end_yaml <- which(md == "---")[2]
  body <- md[-seq_len(end_yaml)]
  body <- sub("^# ", "## ", body)
  body <- gsub("\\{width=100%\\}", "", body)
  c(paste("#", st$title %||% "Analysis"), "",
    paste0("*", paste(c(st$author[nzchar(st$author %||% "")], format(Sys.Date(), "%B %d, %Y")), collapse = " · "), "*"),
    "", "Generated by the VRM Pipeline. Run `pipeline.R` from the repository root to reproduce it.", "", body)
}

# Write everything to push into a staging folder; returns repo path -> local file.
stage_outputs <- function(st, folder, include, script, data = NULL) {
  dir <- tempfile("vrm-sync-")
  dir.create(file.path(dir, "figures"), recursive = TRUE)
  out <- character(0)
  add <- function(rel, file) out[[paste(c(folder[nzchar(folder)], rel), collapse = "/")]] <<- file

  figs <- vapply(seq_along(st$figures), function(i) {
    rel <- sprintf("figures/figure-%02d.png", i)
    ggplot2::ggsave(file.path(dir, rel), st$figures[[i]]$plot, width = 7, height = 4.5, dpi = 200, bg = "white")
    rel
  }, "")
  if ("figures" %in% include) for (f in figs) add(f, file.path(dir, f))
  if ("script" %in% include) {
    writeLines(script, file.path(dir, "pipeline.R"))
    add("pipeline.R", file.path(dir, "pipeline.R"))
  }
  if ("readme" %in% include) {
    st_md <- st
    if (!"figures" %in% include) st_md$figures <- list()
    writeLines(readme_markdown(st_md, figs[seq_along(st_md$figures)]), file.path(dir, "README.md"))
    add("README.md", file.path(dir, "README.md"))
  }
  if ("docx" %in% include) {
    build_report(st, "docx", file.path(dir, "report.docx"))
    add("report.docx", file.path(dir, "report.docx"))
  }
  if ("latex" %in% include) {
    z <- file.path(dir, "latex.zip")
    build_report(st, "latex", z)
    utils::unzip(z, exdir = file.path(dir, "latex"))
    for (f in utils::unzip(z, list = TRUE)$Name) add(file.path("latex", f), file.path(dir, "latex", f))
  }
  if ("data" %in% include && !is.null(data)) {
    utils::write.csv(data, file.path(dir, "analysis_data.csv"), row.names = FALSE)
    add("analysis_data.csv", file.path(dir, "analysis_data.csv"))
  }
  out
}
