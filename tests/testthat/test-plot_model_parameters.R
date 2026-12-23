test_that("plot_model_parameters works for 2-component model with set-size only", {
  fit_df <- data.frame(
    id = rep(1:3, each = 2),
    set_size = rep(c(2, 4), 3),
    kappa = c(5.0, 4.0, 6.0, 4.5, 5.5, 3.5),
    p_t = c(0.90, 0.80, 0.85, 0.75, 0.90, 0.70),
    p_u = c(0.10, 0.20, 0.15, 0.25, 0.10, 0.30)
  )

  p <- plot_model_parameters(
    model_fit = fit_df,
    model = "2_component",
    set_size_var = "set_size"
  )

  expect_s3_class(p, "ggplot")
  built <- ggplot2::ggplot_build(p)
  expect_equal(nrow(built$layout$layout), 3L)

  res <- plot_model_parameters(
    model_fit = fit_df,
    model = "2_component",
    set_size_var = "set_size",
    return_data = TRUE
  )

  expect_type(res, "list")
  expect_s3_class(res$plot, "ggplot")
  expect_equal(res$data, fit_df)
})

test_that("plot_model_parameters supports custom set_size_var for 2-component fit", {
  fit_df <- data.frame(
    id = rep(1:2, each = 2),
    ss = rep(c(2, 4), 2),
    kappa = c(5.0, 4.0, 6.0, 4.5),
    p_t = c(0.90, 0.80, 0.85, 0.75),
    p_u = c(0.10, 0.20, 0.15, 0.25)
  )

  res <- plot_model_parameters(
    model_fit = fit_df,
    model = "2_component",
    set_size_var = "ss",
    return_data = TRUE
  )

  expect_s3_class(res$plot, "ggplot")
  expect_equal(names(res$data), names(fit_df))
})

test_that("plot_model_parameters works on fit_mixtur 2-component output with set-size only", {
  sub <- bays2009_full[
    bays2009_full$id %in% 1:2 &
      bays2009_full$duration == 500 &
      bays2009_full$set_size %in% c(2, 4),
  ]

  fit <- fit_mixtur(
    data = sub,
    model = "2_component",
    unit = "radians",
    set_size_var = "set_size"
  )

  p <- plot_model_parameters(
    model_fit = fit,
    model = "2_component",
    set_size_var = "set_size"
  )

  expect_s3_class(p, "ggplot")
  built <- ggplot2::ggplot_build(p)
  expect_equal(nrow(built$layout$layout), 3L)
})
