test_that("execution returns formatted strings", {
  if(!maxima.env$maxima$isInstalled()) 
    skip("Maxima not installed")

  maxima.start(restart = TRUE)

  to <- maxima.get("jacobian( [alpha / (alpha + beta), 1 / sqrt(alpha + beta)], [alpha, beta] );")
  expected_list <- readRDS(test_path("fixtures", "test_execute_expected_list_1.rds"))
  e <- list(alpha = 0.3, beta = 0.5)
  expect_equal(
    object = eval(attr(to, "parsed"), e), 
    expected = eval(attr(expected_list, "parsed"), e))

  # collapse the (possibly multi-line) linear form into one string
  lin <- paste(to$wol$linear, collapse = "")

  # loose structural checks — stable across Maxima versions/backends,
  # since they don't pin term order, spacing, or rendering
  expect_match(lin, "matrix")                      # it's a matrix result
  expect_match(lin, "alpha")                       # the variables appear
  expect_match(lin, "beta")
  expect_match(lin, "sqrt|\\^\\(3/2\\)")           # the 1/sqrt entry's derivative

  maxima.start(restart = TRUE)

  to <- maxima.get("2+2$")
  # expect_s3_class(to, "maxima")
  expect_type(to, "list")
  expect_length(to, 0L)
  expect_match(attr(to, "input.label"), "^%\\i[[:digit::]]*$")
  expect_match(attr(to, "output.label"), "^\\%o[[:digit::]]*$")
  expect_equal(attr(to, "command"), "2+2$")
  expect_true(attr(to, "suppressed"))
})
