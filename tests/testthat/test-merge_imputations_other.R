test_that("merge_imputations accepts a list of imputed data frames", {
  skip_if_not_installed("mice")
  imp <- mice::mice(mice::nhanes, m = 3, maxit = 2, printFlag = FALSE, seed = 1)
  imp_list <- lapply(1:3, function(i) mice::complete(imp, i))
  out_mids <- merge_imputations(mice::nhanes, imp)
  out_list <- merge_imputations(mice::nhanes, imp_list)
  expect_identical(out_list, out_mids)
  expect_false(anyNA(out_list))
})

test_that("merge_imputations accepts amelia objects", {
  skip_if_not_installed("Amelia")
  data(africa, package = "Amelia")
  set.seed(1)
  imp <- Amelia::amelia(africa, m = 3, ts = "year", cs = "country", p2s = 0)
  out <- merge_imputations(africa, imp)
  expect_false(anyNA(out))
  # merged value is the mean of the imputed values
  miss <- which(is.na(africa$trade))
  manual <- rowMeans(sapply(imp$imputations, function(d) d$trade[miss]))
  expect_equal(out$trade[miss], manual, ignore_attr = TRUE)
})

test_that("merge_imputations rejects other objects", {
  expect_error(merge_imputations(mtcars, 1), "`imp` must be")
})

test_that("merge_imputations matches list input by variable name", {
  skip_if_not_installed("mice")
  imp <- mice::mice(mice::nhanes, m = 3, maxit = 2, printFlag = FALSE, seed = 1)
  imp_list <- lapply(1:3, function(i) mice::complete(imp, i))
  reordered <- lapply(imp_list, function(d) d[, c("chl", "hyp", "bmi", "age")])
  expect_identical(
    merge_imputations(mice::nhanes, reordered),
    merge_imputations(mice::nhanes, imp_list)
  )
  # variables with missing values must be present in the imputed data frames
  partial <- lapply(imp_list, function(d) d[, c("age", "bmi")])
  expect_error(merge_imputations(mice::nhanes, partial), "hyp, chl")
})

test_that("merge_imputations ignores failed amelia imputations", {
  dat <- data.frame(x = c(1.5, NA, 3), y = 1:3)
  filled <- function(value) replace(dat, is.na(dat), value)
  # Amelia stores `NA` if the covariance matrix of an imputation is not invertible
  imp <- structure(
    list(imputations = list(imp1 = filled(2), imp2 = NA, imp3 = filled(4))),
    class = "amelia"
  )
  expect_warning(out <- merge_imputations(dat, imp), "1 of 3 imputations")
  expect_identical(out, data.frame(x = c(1.5, 3, 3)))

  imp$imputations <- list(imp1 = NA)
  expect_error(merge_imputations(dat, imp), "no imputed data frames")
})
