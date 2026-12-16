testthat::local_edition(3)

## Report 07 reads its design numbers from the pipeline's own files with `.src_num(file, pattern)`.
## A pattern that stops matching prints "(not found)" in the report, as the buffer width did once
## `bufferDist = 20000` in _targets.R became `bufferDist = preamble_buffer_m`. So every pattern is
## checked against the file it reads.

root <- test_path("..", "..")
qmd <- readLines(file.path(root, "reports", "07-best-practices.qmd"))
calls <- regmatches(qmd, regexpr("\\.src_num\\(\"[^\"]+\", \"(\\\\.|[^\"\\\\])*\"", qmd))

test_that("report 07 reads its design numbers from the pipeline files", {
  expect_gte(length(calls), 6L)
})

for (cl in calls) {
  args <- eval(parse(text = paste0("list(", sub("^\\.src_num\\(", "", cl), ")")))
  test_that(sprintf("report 07's pattern '%s' matches %s", args[[2]], args[[1]]), {
    lines <- readLines(file.path(root, args[[1]]))
    hits <- Filter(length, regmatches(lines, regexec(args[[2]], lines)))
    expect_gte(length(hits), 1L)
    expect_false(anyNA(suppressWarnings(as.numeric(hits[[1]][-1]))))
  })
}
