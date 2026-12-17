log_file <- tempfile("ctsemgui-tests-", fileext = ".log")
log_connection <- file(log_file, open = "wt")
sink(log_connection, type = "output")
sink(log_connection, type = "message")

results <- NULL
failure <- tryCatch(
  {
    results <- testthat::test_local(
      ".",
      reporter = "summary",
      stop_on_failure = TRUE,
      stop_on_warning = TRUE
    )
    NULL
  },
  error = function(error) error
)

sink(type = "message")
sink(type = "output")
close(log_connection)

if (!is.null(failure)) {
  cat(readLines(log_file, warn = FALSE), sep = "\n")
  unlink(log_file)
  stop(conditionMessage(failure), call. = FALSE)
}

unlink(log_file)

times <- as.data.frame(results)[c("file", "real")]
times <- sort(tapply(times$real, times$file, sum), decreasing = TRUE)
cat(sprintf("All tests passed in %.0f s. Slowest files:\n", sum(times)))
cat(sprintf("%7.1f s  %s\n", head(times, 10), names(head(times, 10))), sep = "")
