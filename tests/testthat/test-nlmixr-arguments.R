test_that("nlmixr controller handles a missing fit without loading nlmixr", {
  expect_null(pmx_nlmixr())
  expect_null(pmx_nlmixr(conts = c("cl", "v")))
  error <- tryCatch(pmx_plot_individual(pmx_nlmixr()), error = identity)
  expect_s3_class(error, "error")
})

make_multi_endpoint_nlmixr_fit <- function(with_augpred = TRUE) {
  df <- data.frame(
    ID = factor(c(1, 1, 1, 1, 2, 2, 2, 2)),
    TIME = c(1, 2, 1, 2, 1, 2, 1, 2),
    DV = c(10, 5, 80, 70, 12, 6, 85, 75),
    PRED = c(9, 5.5, 82, 72, 11, 5.8, 84, 74),
    IPRED = c(9.8, 5.1, 80.5, 70.2, 11.9, 5.9, 85.1, 74.8),
    RES = c(1, -0.5, -2, -2, 1, 0.2, 1, 1),
    IRES = c(0.2, -0.1, -0.5, -0.2, 0.1, 0.1, -0.1, 0.2),
    IWRES = c(0.2, -0.1, -0.05, -0.02, 0.1, 0.1, -0.01, 0.02),
    NPDE = c(0.1, -0.2, 0.3, -0.1, 0.2, 0.0, -0.1, 0.2),
    NPD = c(0.1, -0.2, 0.3, -0.1, 0.2, 0.0, -0.1, 0.2),
    EPRED = c(9, 5.5, 82, 72, 11, 5.8, 84, 74),
    CWRES = c(0.1, -0.2, 0.3, -0.1, 0.2, 0.0, -0.1, 0.2),
    CPRED = c(9, 5.5, 82, 72, 11, 5.8, 84, 74),
    DVID = c(1L, 1L, 2L, 2L, 1L, 1L, 2L, 2L),
    CMT = factor(c("cp", "cp", "effect", "effect", "cp", "cp", "effect", "effect")),
    eta.cl = c(0.1, 0.1, 0.1, 0.1, -0.1, -0.1, -0.1, -0.1)
  )
  fit <- df
  attr(fit, "omega") <- matrix(0.1, nrow = 1, ncol = 1, dimnames = list("eta.cl", "eta.cl"))
  attr(fit, "eta") <- data.frame(ID = c(1, 2), eta.cl = c(0.1, -0.1))
  attr(fit, "parFixedDf") <- data.frame(
    Estimate = 1.0, SE = 0.1, `%RSE` = 10,
    row.names = "tcl", check.names = FALSE
  )
  attr(fit, "iniDf") <- data.frame(
    name = c("tcl", "eta.cl", "add.err"),
    est = c(1.0, 0.1, 0.5),
    neta1 = c(NA, 1, NA),
    err = c(NA, NA, "add"),
    stringsAsFactors = FALSE
  )
  attr(fit, "objf") <- 100.0
  attr(fit, "fitMergeInner") <- df
  attr(fit, "ui") <- list(predDf = data.frame(
    cond = c("cp", "effect"),
    cmt = c(5L, 4L),
    dvid = c(1L, 2L),
    stringsAsFactors = FALSE
  ))
  cls <- if (with_augpred) "mockNlmixr2FitAug" else "mockNlmixr2FitNoAug"
  class(fit) <- c(cls, "nlmixr2FitData", "data.frame")
  fit
}

test_that("pmx_nlmixr supports atomic and pmx_endpoint filtering for multi-endpoint fits", {
  dollar_fn <- function(x, name) attr(x, name)
  registerS3method("$", "mockNlmixr2FitAug", dollar_fn, envir = baseenv())
  registerS3method("$", "mockNlmixr2FitNoAug", dollar_fn, envir = baseenv())
  registerS3method(
    "augPred",
    "mockNlmixr2FitAug",
    function(object, ...) {
      base <- expand.grid(
        id = factor(c(1, 2)),
        time = c(1, 2),
        Endpoint = factor(c("cp", "effect")),
        ind = factor(c("Population", "Individual", "Observed"))
      )
      base$values <- seq_len(nrow(base)) * 1.0
      base
    },
    envir = asNamespace("nlme")
  )

  fit <- make_multi_endpoint_nlmixr_fit(with_augpred = TRUE)

  ctr_num <- pmx_nlmixr(fit, dvid = "DVID", endpoint = 1)
  expect_s3_class(ctr_num, "pmxClass")
  expect_s3_class(ctr_num$endpoint, "pmxEndpointClass")
  expect_identical(ctr_num$endpoint$code, "1")
  expect_identical(unique(ctr_num$input$DVID), 1L)
  expect_identical(unique(ctr_num$data$predictions$DVID), 1L)
  expect_true("DVID" %in% names(ctr_num$data$IND))
  expect_false("" %in% names(ctr_num$data$IND))
  expect_identical(unique(as.character(ctr_num$data$IND$DVID)), "cp")
  expect_s3_class(pmx_plot_individual(ctr_num), "ggplot")
  expect_s3_class(pmx_plot_dv_pred(ctr_num), "ggplot")

  ctr_chr <- pmx_nlmixr(fit, dvid = "DVID", endpoint = "2")
  expect_identical(ctr_chr$endpoint$code, "2")
  expect_identical(unique(ctr_chr$input$DVID), 2L)
  expect_identical(unique(as.character(ctr_chr$data$IND$DVID)), "effect")

  ctr_cmt <- pmx_nlmixr(fit, endpoint = "effect")
  expect_identical(ctr_cmt$dvid, "CMT")
  expect_identical(unique(as.character(ctr_cmt$input$CMT)), "effect")
  expect_identical(unique(as.character(ctr_cmt$data$IND$CMT)), "effect")

  ctr_obj <- pmx_nlmixr(fit, dvid = "DVID", endpoint = pmx_endpoint(code = "1"))
  expect_identical(unique(ctr_obj$input$DVID), 1L)

  expect_error(pmx_nlmixr(fit, dvid = "DVID"), "multiple endpoints")
  expect_error(pmx_nlmixr(fit, dvid = "DVID", endpoint = 99), "No observations data for endpoint 99")
  expect_error(pmx_nlmixr(fit, dvid = "MISSING", endpoint = 1), "ggPMX can not filter by endpoint 1")

  fit_no_aug <- make_multi_endpoint_nlmixr_fit(with_augpred = FALSE)
  expect_message(
    ctr_no_aug <- pmx_nlmixr(fit_no_aug, dvid = "DVID", endpoint = 2),
    "Error creating finegrid"
  )
  expect_identical(unique(ctr_no_aug$data$IND$DVID), 2L)
})
