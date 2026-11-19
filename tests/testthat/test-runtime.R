test_that("the runtime shuts down, and starts again on next use", {
  # R's exit finalizer and .onUnload() call this
  ex <- ic_example_repo()
  ic_runtime_shutdown_()
  expect_false(ic_runtime_shutdown_())  # nothing running now
  s <- ic_session_readonly(ic_repo_open(ex$path, authorize = ex$authorize), branch = "main")
  expect_length(ic_get(s, "from_bin/c/0/0"), 3072L)
  expect_true(ic_runtime_shutdown_())
  expect_length(ic_get(s, "from_bin/c/1/0"), 3072L)  # a session made before shutdown still reads
})

test_that("a forked child gets an error, not a hang", {
  skip_on_os("windows")  # no fork
  ex <- ic_example_repo()
  s <- ic_session_readonly(ic_repo_open(ex$path, authorize = ex$authorize), branch = "main")
  expect_length(ic_get(s, "from_bin/c/0/0"), 3072L)  # the runtime exists in this process now
  job <- parallel::mcparallel(
    tryCatch(ic_get(s, "from_bin/c/0/0"), icechunk_fork = function(e) conditionMessage(e))
  )
  res <- parallel::mccollect(job, wait = FALSE, timeout = 30)
  if (is.null(res)) {
    tools::pskill(job$pid)
    parallel::mccollect(job, wait = FALSE)
    fail("the forked child hung")
  }
  expect_match(res[[1]], "forked process", fixed = TRUE)
  # and this process is unaffected
  expect_length(ic_get(s, "from_bin/c/1/0"), 3072L)
})

test_that("worker threads: ICECHUNK_R_THREADS, else 2 under check limits, else 4", {
  # read when the runtime starts, so shut it down around each setting
  on.exit(ic_runtime_shutdown_(), add = TRUE)
  workers <- function(...) {
    withr::local_envvar(...)
    ic_runtime_shutdown_()
    ic_runtime_workers_()
  }
  expect_equal(workers(ICECHUNK_R_THREADS = "3", `_R_CHECK_LIMIT_CORES_` = "TRUE"), 3L)
  expect_equal(workers(ICECHUNK_R_THREADS = NA, `_R_CHECK_LIMIT_CORES_` = "TRUE"), 2L)
  expect_equal(workers(ICECHUNK_R_THREADS = NA, `_R_CHECK_LIMIT_CORES_` = "false"), 4L)
  expect_equal(workers(ICECHUNK_R_THREADS = "0", `_R_CHECK_LIMIT_CORES_` = NA), 4L)
})
