testthat::local_edition(3)

## landweb_drive_sync() (R/drive_sync.R): the LandWeb login around workflowtools::drive_sync(),
## against a fake Drive: no googledrive, no network. The sync itself is tested in workflowtools.

root <- test_path("..", "..")
source(file.path(root, "R", "drive_sync.R"), local = TRUE)

folder_mime <- "application/vnd.google-apps.folder"

## A Drive in memory holding the destination folder "DEST". `api` has the functions
## workflowtools::drive_sync() calls; items are stored under the ids it fetches with new_ids();
## `state$calls` names every call made; Drive reports `user` as the logged-in account.
fake_drive <- function(user = "landweb@landweb-343704.iam.gserviceaccount.com") {
  state <- new.env()
  state$items <- data.frame(
    id = "DEST",
    parent = NA_character_,
    name = "v3",
    md5 = NA_character_,
    mime_type = folder_mime
  )
  state$calls <- character()
  state$g <- 0L
  add <- function(parent, name, md5, mime_type, id) {
    state$items <- rbind(
      state$items,
      data.frame(id = id, parent = parent, name = name, md5 = md5, mime_type = mime_type)
    )
    id
  }
  log <- function(what) state$calls <- c(state$calls, what)
  api <- list(
    login = function() {
      log("login")
      invisible(TRUE)
    },
    user = function() user,
    ls = function(id) {
      log("ls")
      state$items[state$items$parent %in% id, c("name", "id", "md5", "mime_type")]
    },
    mkdir = function(name, parent, id) {
      log("mkdir")
      add(parent, name, NA_character_, folder_mime, id)
    },
    upload = function(file, parent, name, id) {
      log("upload")
      add(parent, name, unname(tools::md5sum(file)), "application/octet-stream", id)
    },
    update = function(id, file) {
      log("update")
      state$items$md5[state$items$id == id] <- unname(tools::md5sum(file))
      id
    },
    retry = function(fn) fn(),
    new_ids = function(n) {
      ids <- sprintf("gen%03d", state$g + seq_len(n))
      state$g <- state$g + as.integer(n)
      ids
    },
    in_fork = function() invisible(TRUE)
  )
  list(api = api, state = state)
}

## files under a temporary root: 05-X.pdf and figures/a.png
local_bundle <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(dir, "figures"))
  writeLines("pdf", file.path(dir, "05-X.pdf"))
  writeLines("a", file.path(dir, "figures", "a.png"))
  dir
}
bundle_files <- function(dir) file.path(dir, c("05-X.pdf", "figures/a.png"))

test_that("without GOOGLEDRIVE_AUTH nothing is sent, and the error says what to set", {
  withr::local_envvar(GOOGLEDRIVE_AUTH = "")
  dir <- local_bundle()
  expect_error(
    landweb_drive_sync(bundle_files(dir), dir, "DEST", dry_run = FALSE),
    "GOOGLEDRIVE_AUTH is not set"
  )
})

test_that("the key in GOOGLEDRIVE_AUTH is the one the real Drive functions log in with", {
  skip_if_not_installed("workflowtools", "0.0.23.9001")
  fd <- fake_drive()
  seen <- new.env()
  local_mocked_bindings(
    drive_api = function(key = NULL, ...) {
      seen$key <- key
      fd$api
    },
    .package = "workflowtools"
  )
  withr::local_envvar(GOOGLEDRIVE_AUTH = "/keys/landweb-sa.json")
  dir <- local_bundle()
  landweb_drive_sync(bundle_files(dir), dir, "DEST", dry_run = TRUE)
  expect_identical(seen$key, "/keys/landweb-sa.json")
  expect_identical(fd$state$calls[[1]], "login")
})

test_that("a login that is not a service account is refused before anything is listed or sent", {
  skip_if_not_installed("workflowtools", "0.0.23.9001")
  fd <- fake_drive(user = "someone@example.org")
  dir <- local_bundle()
  expect_error(
    landweb_drive_sync(bundle_files(dir), dir, "DEST", dry_run = FALSE, api = fd$api),
    "someone@example.org"
  )
  expect_identical(fd$state$calls, "login")
})

test_that("as the service account, files are sent once and skipped when unchanged", {
  skip_if_not_installed("workflowtools", "0.0.23.9001")
  fd <- fake_drive()
  dir <- local_bundle()
  first <- landweb_drive_sync(
    bundle_files(dir),
    dir,
    "DEST",
    path = "X",
    dry_run = FALSE,
    api = fd$api
  )
  expect_identical(first$action[first$type == "file"], c("upload", "upload"))
  n <- length(fd$state$calls)
  second <- landweb_drive_sync(
    bundle_files(dir),
    dir,
    "DEST",
    path = "X",
    dry_run = FALSE,
    api = fd$api
  )
  expect_identical(second$action[second$type == "file"], c("skip", "skip"))
  expect_false(any(c("mkdir", "upload", "update") %in% fd$state$calls[-seq_len(n)]))
})
