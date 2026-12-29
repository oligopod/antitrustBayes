test_that("all current panel and sparse Stan kernels generate without CmdStan", {
  kernels <- setdiff(.bayes_bridge_kernel_names,
    c("logit_supply", "ces_supply", "logit_stackelberg", "ces_stackelberg"))
  for (kernel in kernels) {
    source <- .cmdstan_kernel_file(kernel)
    expect_true(file.info(source)$size > 0L, info = kernel)
  }
})

test_that("relative panel generation rejects missing and extra likelihood sites", {
  root <- withr::local_tempdir()
  source <- .cmdstan_kernel_file("logit_supply")
  expect_true(file.copy(file.path(dirname(source), "include"), root,
                        recursive = TRUE))
  base <- readLines(source)
  target <- file.path(root, basename(source))
  kernel <- "logit_supply_relative_panel"
  pattern <- "relative_share_ll = relative_gaussian_logpdf("
  at <- which(grepl(pattern, base, fixed = TRUE))
  expect_length(at, 1L)

  rewrapped <- base
  rewrapped[at] <- sub(" = ", " =  ", base[at], fixed = TRUE)
  writeLines(rewrapped, target)
  expect_error(.cmdstan_kernel_file(kernel, stan_root = root),
    paste0(kernel, ".*expected 1 match.*relative_share_ll.*found 0"))

  comments <- c(paste("//", pattern), "/*", pattern, "*/")
  printed <- paste0('        print("', pattern, '");')
  writeLines(c(append(rewrapped, printed, after = at - 1L), comments), target)
  expect_error(.cmdstan_kernel_file(kernel, stan_root = root),
    paste0(kernel, ".*expected 1 match.*relative_share_ll.*found 0"))
  writeLines(c(append(base, printed, after = at - 1L), comments), target)
  generated <- .cmdstan_kernel_file(kernel, stan_root = root)
  generated_lines <- readLines(generated)
  expect_identical(tail(generated_lines, length(comments)), comments)
  expect_true(printed %in% generated_lines)

  repeated <- base
  repeated[at] <- paste(base[at], pattern)
  writeLines(repeated, target)
  expect_error(.cmdstan_kernel_file(kernel, stan_root = root),
    paste0(kernel, ".*expected 1 match.*relative_share_ll.*found 2"))

  # Supply kernels have no score indexed by ordered partition state.
  unexpected <- append(base, "  score[kk] += relative_gaussian_logpdf(")
  writeLines(unexpected, target)
  expect_error(.cmdstan_kernel_file(kernel, stan_root = root),
    paste0(kernel, ".*expected 0 match.*score.*found 1"))
})

test_that("generated kernels reject missing or ambiguous block anchors", {
  root <- withr::local_tempdir()
  source <- .cmdstan_kernel_file("logit_stackelberg")
  expect_true(file.copy(file.path(dirname(source), "include"), root,
                        recursive = TRUE))
  base <- readLines(source)
  target <- file.path(root, basename(source))

  writeLines(append(base, "model {"), target)
  expect_error(.cmdstan_kernel_file("logit_stackelberg_sparse", stan_root = root),
    "logit_stackelberg_sparse.*expected 1 match.*model.*found 2")
  expect_error(.cmdstan_kernel_file("logit_ordered_panel", stan_root = root),
    "logit_stackelberg_panel.*expected 1 match.*model.*found 2")

  base[base == "parameters {"] <- "parameters  {"
  writeLines(base, target)
  expect_error(.cmdstan_kernel_file("logit_stackelberg_relative_panel", stan_root = root),
    "logit_stackelberg_relative_panel.*expected 1 match.*parameters.*found 0")
})
