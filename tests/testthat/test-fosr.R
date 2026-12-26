library(refund)
library(dplyr)

context("fosr plots")

test_that("plot_shiny.fosr works when fosr.obj$data is a tbl_df", {
  data(DTI)
  DTI_df = DTI[complete.cases(DTI), ]
  DTI_tbl = as_tibble(select(DTI_df, ID, visit, pasat, sex))
  DTI_tbl$cca = unclass(DTI_df$cca)

  fit_tbl = bayes_fosr(cca ~ pasat + sex, data = DTI_tbl)
  expect_s3_class(fit_tbl$data, "tbl_df")

  app = plot_shiny(fit_tbl)
  expect_s3_class(app, "shiny.appobj")

  srv = app$serverFuncSource()
  formals(srv) = c(formals(srv), alist(session = NULL))

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  shiny::testServer(srv, {
    session$setInputs(
      CovarChoice = 1,
      CovarChoice2 = 1,
      pasat = 50,
      sex = levels(DTI_df$sex)[1],
      CoefChoice = 1,
      residOptions = 1
    )

    expect_s3_class(plotInputSpagheti(), "ggplot")
    session$setInputs(CovarChoice = 2)
    expect_s3_class(plotInputSpagheti(), "ggplot")

    expect_s3_class(plotInputLasagna(), "gtable")
    session$setInputs(CovarChoice2 = 2)
    expect_s3_class(plotInputLasagna(), "gtable")
    session$setInputs(CovarChoice2 = 3)
    expect_s3_class(plotInputLasagna(), "gtable")

    expect_s3_class(plotInputFittedVal(), "ggplot")
    expect_s3_class(plotInputCoefFunc(), "ggplot")
    expect_s3_class(plotInputResid(), "ggplot")
    session$setInputs(residOptions = 2)
    expect_s3_class(plotInputResid(), "ggplot")
    session$setInputs(residOptions = 3)
    expect_s3_class(plotInputResid(), "ggplot")
  })
})

test_that("plot_shiny.fosr handles character covariates and AsIs response in tbl_df", {
  set.seed(123)
  n = 40
  D = 15
  response_mat = matrix(rnorm(n * D), nrow = n, ncol = D)
  dat_tbl = tibble(
    grp = sample(c("a", "b"), n, replace = TRUE),
    x = seq(-1, 1, length.out = n)
  )
  dat_tbl$response = I(response_mat)

  fit_tbl = bayes_fosr(response ~ x + grp, data = dat_tbl)
  app = plot_shiny(fit_tbl)
  expect_s3_class(app, "shiny.appobj")

  srv = app$serverFuncSource()
  formals(srv) = c(formals(srv), alist(session = NULL))

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  shiny::testServer(srv, {
    session$setInputs(
      CovarChoice = 2,
      CovarChoice2 = 3,
      x = 0,
      grp = "a",
      CoefChoice = 1,
      residOptions = 1
    )

    expect_s3_class(plotInputSpagheti(), "ggplot")
    expect_s3_class(plotInputLasagna(), "gtable")
    expect_s3_class(plotInputFittedVal(), "ggplot")
    expect_s3_class(plotInputCoefFunc(), "ggplot")
    expect_s3_class(plotInputResid(), "ggplot")
  })
})

test_that("makeLasagna and bakeLasagna accept tbl_df directly", {
  data(DTI)
  DTI_df = DTI[complete.cases(DTI), ]
  DTI_tbl = as_tibble(select(DTI_df, ID, visit, pasat, sex))
  DTI_tbl$cca = unclass(DTI_df$cca)

  res = refund.shiny:::makeLasagna(data = DTI_tbl, outcome = "cca", covariate = "pasat")
  expect_s3_class(res$data.long, "data.frame")
  plots = refund.shiny:::bakeLasagna(data = DTI_tbl, data.long = res$data.long, covariate = "pasat")
  expect_s3_class(plots$lasagnaPlot, "ggplot")
  expect_s3_class(plots$densityPlot, "ggplot")
})
