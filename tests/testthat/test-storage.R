# the storage rule: apps read published files from the storage host (STORAGE_BASE), never from the retired
# s3 bucket. the scan covers executed code (every *.R and *.qmd outside tests/), not docs.

dir_repo <- normalizePath(file.path(test_path(), "..", ".."))

# the pattern is assembled from parts so this file never matches itself by accident
s3_regex <- paste0(
  "s3[.-]([a-z0-9-]+[.])?", "amazon", "aws[.]com",
  "|", "\\bs3://",
  "|", "oceanmetrics[.]io", "-public")

# paths (relative to the repo root) that may name s3 although they are executed: none.
# add an entry as `"path" = "reason"` only when a reference must stay
allow_s3 <- c()

code_files <- function(dir = dir_repo) {
  f <- list.files(dir, pattern = "[.](R|r|qmd|Rmd|sh|py)$", recursive = T)
  f[!grepl("^tests/", f)]
}

find_s3 <- function(lines) {
  which(grepl(s3_regex, lines, ignore.case = T, perl = T))
}

test_that("find_s3 matches every form of the bucket address and nothing else", {
  bucket <- paste0("oceanmetrics.io", "-public")
  host   <- paste0("s3.us-east-1.", "amazon", "aws.com")
  expect_equal(
    find_s3(c(
      "x <- 1",
      paste0("https://", host, "/", bucket, "/indicators.pmtiles"),
      paste0("https://", bucket, ".s3.", "amazon", "aws.com/a"),
      paste0("s3", "://", bucket, "/a"),
      "https://storage.oceanmetrics.io/indicators.pmtiles",
      "css3 and https://aws.amazon.com/")),
    2:4)
})

test_that("STORAGE_BASE is the storage host and the pmtiles url is built from it", {
  exprs  <- parse(file.path(dir_repo, "indicators", "app.R"), keep.source = F)
  is_set <- function(e, nm) is.call(e) && identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name(nm))
  e_base <- Filter(\(e) is_set(e, "STORAGE_BASE"), exprs)
  e_url  <- Filter(\(e) is_set(e, "pmtiles_url"),  exprs)
  expect_length(e_base, 1)
  expect_length(e_url, 1)
  expect_equal(e_base[[1]][[3]], "https://storage.oceanmetrics.io")
  expect_match(deparse(e_url[[1]][[3]]), "{STORAGE_BASE}/indicators/legacy/indicators.pmtiles", fixed = T)

  # no other file types a storage url of its own
  n_literal <- sum(vapply(
    code_files(),
    \(f) sum(grepl("https://storage.oceanmetrics.io", readLines(file.path(dir_repo, f), warn = F), fixed = T)),
    integer(1)))
  expect_equal(n_literal, 1)
})

test_that("no executed code names the s3 host or bucket", {
  files <- setdiff(code_files(), names(allow_s3))
  expect_gt(length(files), 0)
  hits  <- unlist(lapply(files, \(f) {
    i <- find_s3(readLines(file.path(dir_repo, f), warn = F))
    if (length(i)) paste0(f, ":", i) else character(0)
  }))
  expect_equal(hits, character(0))
  expect_true(all(nzchar(allow_s3)))
})
