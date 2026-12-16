root <- test_path("..", "..")

## every `log_file = <value>` argument anywhere in a file, deparsed, in order
log_file_args <- function(path) {
  found <- character()
  walk <- function(e) {
    if (is.call(e)) {
      if ("log_file" %in% names(e)) {
        found[[length(found) + 1L]] <<- paste(deparse(e[["log_file"]]), collapse = "")
      }
      for (a in as.list(e)[-1L]) {
        walk(a)
      }
    }
  }
  for (e in parse(path, keep.source = FALSE)) {
    walk(e)
  }
  found
}

test_that("every stage logs under outputs/ (shared storage), not the host-local logs/", {
  args <- log_file_args(file.path(root, "_targets.R"))
  expect_gte(length(args), 8L)
  expect_true(all(grepl('file\\.path\\("outputs"', args)))
  expect_false(any(grepl('file\\.path\\("logs"', args)))
})
