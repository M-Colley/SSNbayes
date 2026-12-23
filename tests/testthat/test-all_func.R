test_that("mylm works", {
  expect_equal(mylm(formula = Petal.Length ~ Sepal.Length + Sepal.Width, data = iris)$y[1], 1.4)
})


test_that("mylm works2", {
  expect_equal(mylm(formula = Petal.Length ~ Sepal.Length + Sepal.Width, data = iris)$X[1,2], 5.1)
})

test_that("ssnbayes help example formula matches clear_obs.RDS columns", {
  rd_path <- test_path("../../man/ssnbayes.Rd")
  rd <- if (file.exists(rd_path)) {
    tools::parse_Rd(rd_path)
  } else {
    tools::Rd_db("SSNbayes")[["ssnbayes.Rd"]]
  }
  expect_false(is.null(rd))

  ex_idx <- vapply(rd, function(x) identical(attr(x, "Rd_tag"), "\\examples"), logical(1))
  ex_text <- paste(unlist(rd[ex_idx]), collapse = "")
  m <- regmatches(ex_text, regexpr("formula[[:space:]]*=[[:space:]]*[^,\n]+", ex_text))
  expect_length(m, 1L)
  expect_true(nzchar(m))

  ex_formula <- stats::as.formula(sub("^formula[[:space:]]*=[[:space:]]*", "", m))

  obs_path <- system.file("extdata", "clear_obs.RDS", package = "SSNbayes")
  if (!nzchar(obs_path)) {
    obs_path <- test_path("../../inst/extdata/clear_obs.RDS")
  }
  expect_true(file.exists(obs_path))
  clear_obs <- readRDS(obs_path)

  expect_true(all(all.vars(ex_formula) %in% names(clear_obs)))
  mf <- stats::model.frame(ex_formula, data = clear_obs)
  expect_gt(nrow(mf), 0L)
})
