## Calls of the classed errors the suite caught

test_that("an error raised through an exported function names it", {
  rows <- do.call(rbind, error_calls$rows)
  skip_if(is.null(rows), "no error was recorded in this run")
  ns <- asNamespace("samplyr")
  # Methods of other packages' generics are registered there, so they and
  # their generics are read from the NAMESPACE.
  methods <- getNamespaceInfo(ns, "S3methods")
  public <- c(
    getNamespaceExports(ns),
    methods[, 1L],
    paste(methods[, 1L], methods[, 2L], sep = ".")
  )
  through_public <- rows[rows$entry %in% public, ]
  internal <- !is.na(through_public$head) &
    !through_public$head %in% public
  leaks <- unique(through_public[internal, ])
  rownames(leaks) <- NULL
  expect_identical(
    nrow(leaks),
    0L,
    info = paste(
      capture.output(print(leaks)),
      collapse = "\n"
    )
  )
})
