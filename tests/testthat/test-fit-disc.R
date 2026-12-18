make_fit_disc_data <- function(n = 100) {
  set.seed(1)
  x <- runif(n)
  y <- stats::rbinom(n, 1, 1 / (1 + exp(-(x - 0.5) * 4)))
  list(
    disc = list(Disc.data = data.frame(x = as.numeric(cut(x, c(0, 0.33, 0.66, 1))), labels = y)),
    data_train = data.frame(x = x, labels = y)
  )
}

test_that("fit_disc fits glm and speedglm models", {
  d <- make_fit_disc_data()
  expect_s3_class(fit_disc(d$disc, d$data_train, type = "glm"), "glm")
  if (is_speedglm_installed()) {
    expect_s3_class(fit_disc(d$disc, d$data_train, type = "speedglm"), "speedglm")
  }
})

test_that("fit_disc falls back on glm with a warning when speedglm fails", {
  skip_if_not_installed("speedglm")
  d <- make_fit_disc_data()
  with_mocked_bindings(
    {
      expect_warning(
        fit <- fit_disc(d$disc, d$data_train, type = "speedglm"),
        "using glm instead"
      )
    },
    speedglm = function(...) stop("system is computationally singular"),
    .package = "speedglm"
  )
  expect_s3_class(fit, "glm")
  expect_false(inherits(fit, "speedglm"))
})
