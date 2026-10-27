skip_if_not_installed("httr2")
skip_if_not_installed("openssl")
app_dir <- system.file("shiny", "pipeline", "R", package = "vrm")
skip_if(app_dir == "", "pipeline app not found")
env <- new.env()
for (f in c("helpers.R", "github.R")) sys.source(file.path(app_dir, f), envir = env)

# In-memory GitHub: refs, commits, trees and blobs, with fast-forward checks.
fake_github <- function() {
  s <- new.env()
  blob_sha <- function(raw) paste(sprintf("%02x", as.integer(openssl::sha1(
    c(charToRaw(sprintf("blob %d", length(raw))), as.raw(0), raw)))), collapse = "")
  readme <- charToRaw("hello\n")
  s$blobs <- list(); s$blobs[[blob_sha(readme)]] <- readme
  s$trees <- list(t0 = stats::setNames(blob_sha(readme), "README.md"))
  s$commits <- list(c0 = list(tree = "t0", parents = list()))
  s$ref <- "c0"; s$n <- 0; s$calls <- character(0)
  s$advance <- function(path, content) {             # someone else pushes
    raw <- charToRaw(content); sha <- blob_sha(raw); s$blobs[[sha]] <- raw
    s$n <- s$n + 1; tr <- s$trees[[s$commits[[s$ref]]$tree]]; tr[[path]] <- sha
    s$trees[[paste0("t", s$n)]] <- tr
    s$commits[[paste0("c", s$n)]] <- list(tree = paste0("t", s$n), parents = list(s$ref))
    s$ref <- paste0("c", s$n)
  }
  s$handler <- function(req) {
    path <- sub("^https://api.github.com/repos/o/r/?", "", sub("\\?.*$", "", req$url))
    method <- req$method %||% "GET"
    body <- req$body$data
    s$calls <- c(s$calls, paste(method, path))
    json <- function(x, status = 200) httr2::response_json(status, req$url, method, body = x)
    if (path == "" ) return(json(list(private = TRUE, default_branch = "main", html_url = "https://github.com/o/r",
                                      permissions = list(push = TRUE))))
    if (path == "branches") return(json(list(list(name = "main"))))
    if (path == "git/ref/heads/main") return(json(list(object = list(sha = s$ref))))
    if (grepl("^git/commits/", path) && method == "GET")
      return(json(list(tree = list(sha = s$commits[[sub("git/commits/", "", path)]]$tree))))
    if (grepl("^git/trees/", path) && method == "GET") {
      tr <- s$trees[[sub("git/trees/", "", path)]]
      return(json(list(tree = lapply(names(tr), function(p) list(path = p, sha = tr[[p]], type = "blob", size = 1)))))
    }
    if (grepl("^git/blobs/", path) && method == "GET")
      return(json(list(content = jsonlite::base64_enc(s$blobs[[sub("git/blobs/", "", path)]]), encoding = "base64")))
    if (path == "git/blobs" && method == "POST") {
      raw <- jsonlite::base64_dec(body$content); sha <- blob_sha(raw); s$blobs[[sha]] <- raw
      return(json(list(sha = sha), 201))
    }
    if (path == "git/trees" && method == "POST") {
      tr <- s$trees[[body$base_tree]]
      for (e in body$tree) tr[[e$path]] <- e$sha
      s$n <- s$n + 1; id <- paste0("t", s$n); s$trees[[id]] <- tr
      return(json(list(sha = id), 201))
    }
    if (path == "git/commits" && method == "POST") {
      s$n <- s$n + 1; id <- paste0("c", s$n)
      s$commits[[id]] <- list(tree = body$tree, parents = body$parents)
      return(json(list(sha = id), 201))
    }
    if (path == "git/refs/heads/main" && method == "PATCH") {
      if (!isTRUE(body$force) && !identical(s$commits[[body$sha]]$parents[[1]], s$ref))
        return(json(list(message = "Update is not a fast forward"), 422))
      s$ref <- body$sha
      return(json(list(object = list(sha = body$sha))))
    }
    json(list(message = "Not Found"), 404)
  }
  s
}

files_with <- function(...) {
  x <- list(...)
  out <- vapply(names(x), function(p) { f <- tempfile(); writeLines(x[[p]], f); f }, "")
  stats::setNames(out, names(x))
}
remote_files <- function(gh) gh$trees[[gh$commits[[gh$ref]]$tree]]

test_that("parse_repo accepts owner/repo and URLs and rejects junk", {
  expect_equal(env$parse_repo("jdoe/thesis")$full, "jdoe/thesis")
  expect_equal(env$parse_repo("https://github.com/jdoe/thesis.git/")$full, "jdoe/thesis")
  expect_error(env$parse_repo("jdoe"), "owner/repo")
  expect_error(env$parse_repo("jdoe/thesis/extra"), "owner/repo")
})

test_that("git_blob_sha matches git's object id", {
  f <- tempfile(); writeBin(charToRaw("hello\n"), f)
  expect_equal(env$git_blob_sha(f), "ce013625030ba8dba906f756967f9e9ca394464a")  # git hash-object
})

test_that("a sync is one commit; unchanged files are skipped", {
  gh <- fake_github()
  httr2::local_mocked_responses(gh$handler)
  r <- env$parse_repo("o/r")
  files <- files_with(`out/pipeline.R` = "x <- 1", `out/README.md` = "# Report")
  res <- env$gh_push("tok", r, "main", files, "First sync")
  expect_equal(res$status, "pushed")
  expect_setequal(names(remote_files(gh)), c("README.md", "out/pipeline.R", "out/README.md"))
  expect_equal(sum(grepl("^POST git/commits", gh$calls)), 1)
  expect_equal(gh$commits[[gh$ref]]$parents[[1]], "c0")

  again <- env$gh_push("tok", r, "main", files, "Again", last_synced = res$synced)
  expect_equal(again$status, "unchanged")
})

test_that("our own earlier files update; someone else's edits are a conflict", {
  gh <- fake_github()
  httr2::local_mocked_responses(gh$handler)
  r <- env$parse_repo("o/r")
  first <- env$gh_push("tok", r, "main", files_with(`out/pipeline.R` = "v1"), "v1")

  second <- env$gh_push("tok", r, "main", files_with(`out/pipeline.R` = "v2"), "v2", last_synced = first$synced)
  expect_equal(second$status, "pushed")
  expect_equal(second$plan$status, "update")

  gh$advance("out/pipeline.R", "teammate edit\n")
  ref_before <- gh$ref
  n_calls <- length(gh$calls)
  third <- env$gh_push("tok", r, "main", files_with(`out/pipeline.R` = "v3"), "v3", last_synced = second$synced)
  expect_equal(third$status, "conflict")
  expect_equal(third$plan$status, "conflict")
  expect_equal(gh$ref, ref_before)
  expect_false(any(grepl("^POST", gh$calls[-seq_len(n_calls)])))

  forced <- env$gh_push("tok", r, "main", files_with(`out/pipeline.R` = "v3"), "v3", last_synced = second$synced,
                        overwrite = TRUE)
  expect_equal(forced$status, "pushed")
  expect_equal(gh$commits[[gh$ref]]$parents[[1]], ref_before)
})

test_that("a pre-existing file we never synced is not overwritten silently", {
  gh <- fake_github()
  httr2::local_mocked_responses(gh$handler)
  res <- env$gh_push("tok", env$parse_repo("o/r"), "main", files_with(`README.md` = "mine"), "x")
  expect_equal(res$status, "conflict")
})

test_that("a branch that moves mid-sync fails without force", {
  gh <- fake_github()
  racing <- function(req) {
    if (identical(req$method, "PATCH")) gh$advance("other.txt", "race\n")
    gh$handler(req)
  }
  httr2::local_mocked_responses(racing)
  expect_error(env$gh_push("tok", env$parse_repo("o/r"), "main", files_with(`a.R` = "1"), "x"), "branch changed")
  expect_true("other.txt" %in% names(remote_files(gh)))
  expect_false("a.R" %in% names(remote_files(gh)))
})

test_that("connect, list and download data files", {
  gh <- fake_github()
  gh$advance("data/survey.csv", "x,y\n1,2\n")
  httr2::local_mocked_responses(gh$handler)
  info <- env$gh_connect("tok", "o/r")
  expect_true(info$can_push)
  expect_equal(info$default_branch, "main")
  head <- env$gh_head("tok", env$parse_repo("o/r"), "main")
  tr <- env$gh_tree("tok", env$parse_repo("o/r"), head$tree)
  csv <- tr[tr$path == "data/survey.csv", ]
  dest <- env$gh_download("tok", env$parse_repo("o/r"), csv$sha, tempfile(fileext = ".csv"))
  expect_equal(read.csv(dest), data.frame(x = 1L, y = 2L))
})

test_that("errors explain the problem and never contain the token", {
  httr2::local_mocked_responses(function(req)
    httr2::response_json(401, req$url, "GET", body = list(message = "Bad credentials")))
  err <- tryCatch(env$gh_connect("ghp_SECRET123", "o/r"), error = function(e) conditionMessage(e))
  expect_match(err, "token was rejected")
  expect_false(grepl("SECRET123", err))
})
