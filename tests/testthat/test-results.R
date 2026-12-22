test_that("proporciones usan covarianza entre categorias y conservan pruebas sin Excel", {
  design <- srvyr::as_survey_design(
    data.frame(category = factor(c(rep("A", 60), rep("B", 40))), weight = 1),
    weights = weight
  )
  fit <- survey::svymean(~category, design)
  contrast <- survey::svycontrast(fit, c(categoryA = 1, categoryB = -1))
  expected <- 2 * pt(abs(coef(contrast) / survey::SE(contrast)), 99, lower.tail = FALSE)
  result <- obs_prop(design, var = "category", sig = TRUE, formato = FALSE,
                     save_xlsx = FALSE, verbose = FALSE)
  expect_equal(obs_tests(result)$intra_year$nac[[1]][[2]][2], as.numeric(expected))
  expect_null(obs_tests(obs_prop(design, var = "category", save_xlsx = FALSE,
                                verbose = FALSE)))
})

test_that("covarianzas de escalares reproducen contrastes conjuntos de survey", {
  design <- make_nested_psu_design()
  design$variables$group <- rep(c("A", "A", "B", "B"), 6)
  design$variables$y_a <- design$variables$value * (design$variables$group == "A")
  design$variables$z_a <- design$variables$ratio_den * (design$variables$group == "A")
  design$variables$n_a <- as.numeric(design$variables$group == "A")
  design$variables$one <- 1
  totals <- survey::svytotal(~value + y_a + ratio_den + z_a + n_a + one, design)
  for (type in c("mean", "total", "ratio")) {
    fun <- switch(type, mean = obs_media, total = obs_total, ratio = obs_ratio)
    args <- if (type == "ratio") list(num = "value", den = "ratio_den") else list(var = "value")
    result <- do.call(fun, c(list(designs = design, des = "group", sig = TRUE,
                                  save_xlsx = FALSE, verbose = FALSE), args))
    expr <- switch(type, mean = quote(y_a / n_a - value / one),
                   total = quote(y_a - value), ratio = quote(y_a / z_a - value / ratio_den))
    reference <- survey::svycontrast(totals, expr)
    df <- min(result$gl_1[result$group == "A" & !is.na(result$group)], result$gl_1[1])
    expected <- 2 * pt(abs(coef(reference) / survey::SE(reference)), df, lower.tail = FALSE)
    actual <- obs_tests(result)$against_national$group
    expect_equal(actual$p_value_1[actual$group == "A"], as.numeric(expected), tolerance = 1e-10)
  }
})

test_that("estimaciones negativas y casos completos usan fiabilidad coherente", {
  design <- srvyr::as_survey_design(
    data.frame(value = c(rep(-101, 20), rep(99, 20)), denominator = 1, weight = 1),
    weights = weight
  )
  for (fun in list(obs_media, obs_ratio)) {
    args <- if (identical(fun, obs_ratio)) list(num = "value", den = "denominator") else list(var = "value")
    result <- do.call(fun, c(list(designs = design, save_xlsx = FALSE, verbose = FALSE), args))
    expect_gt(result$cv_1, 0.3)
    expect_equal(result$fiabilidad_1, "No Fiable (CV)")
  }
  design$variables$value[1:30] <- NA
  result <- obs_media(design, var = "value", rm_na_var = FALSE,
                      save_xlsx = FALSE, verbose = FALSE)
  expect_equal(result$n_mues_1, 10L)
  expect_equal(result$gl_1, 9L)
  expect_equal(result$N_pob_1, 10)
  expect_equal(result$fiabilidad_1, "No Fiable (gl)")
})

test_that("tests degenerados no declaran igualdad de estimaciones distintas", {
  expect_equal(dosr:::.perform_t_test(100, 0, 30, 100, 0, 30), 1)
  expect_true(is.na(dosr:::.perform_t_test(100, 0, 30, 200, 0, 30)))
  expect_true(is.na(dosr:::.perform_t_test(100, 0, 0, 100, 0, 0)))
  expect_equal(dosr:::.perform_t_test(1e-12, 1e-13, 30, 2e-12, 1e-13, 30),
               dosr:::.perform_t_test(1, 0.1, 30, 2, 0.1, 30))
})

test_that("multi_bin valida valores y permite omitir Excel", {
  design <- make_multi_binary_design()
  result <- multi_bin(design, "x1", save_xlsx = FALSE, verbose = FALSE)
  expect_equal(result$n_universo, 30)
  design$variables$x1 <- 2
  expect_error(multi_bin(design, "x1", save_xlsx = FALSE, verbose = FALSE), "solo 0, 1 o NA")
  design$variables$x1 <- c(rep(NA, 30), rep(1, 10))
  result <- multi_bin(design, "x1", save_xlsx = FALSE, verbose = FALSE)
  expect_equal(result$gl, 5)
})

test_that("resultados serializados exportan todos los tipos sin el diseno original", {
  design <- make_nested_psu_design()
  out <- withr::local_tempdir()
  calls <- list(
    prop = function() obs_prop(design, var = "binary", save_xlsx = FALSE, verbose = FALSE),
    mean = function() obs_media(design, var = "value", save_xlsx = FALSE, verbose = FALSE),
    total = function() obs_total(design, var = "value", save_xlsx = FALSE, verbose = FALSE),
    ratio = function() obs_ratio(design, num = "ratio_num", den = "ratio_den", save_xlsx = FALSE, verbose = FALSE),
    quantile = function() obs_cuantil(design, var = "value", save_xlsx = FALSE, verbose = FALSE)
  )
  for (type in names(calls)) {
    result <- calls[[type]]()
    saveRDS(result, file.path(out, "result.rds"))
    restored <- readRDS(file.path(out, "result.rds"))
    path <- obs_export(restored, out, paste0(type, ".xlsx"), verbose = FALSE)
    expect_true(file.exists(path))
    expect_equal(openxlsx::getSheetNames(path), c("1_Consolidado", "2_nac"))
    expect_equal(nrow(openxlsx::read.xlsx(path)), nrow(result))
  }
  expect_error(obs_export(data.frame(), out), "resultado de obs")
})

test_that("cuantiles no suponen independencia dentro del mismo diseno", {
  design <- make_nested_psu_design()
  design$variables$group <- rep(c("A", "A", "B", "B"), 6)
  expect_warning(result <- obs_cuantil(
    list(design, design), var = "value", des = "group", sig = TRUE,
    save_xlsx = FALSE, verbose = FALSE
  ), "contrastes de cuantiles")
  tests <- obs_tests(result)
  expect_true(all(is.na(tests$against_national$group$p_value_1)))
  expect_equal(tests$against_last_year$nac$p_value_1, 1)
})

test_that("Excel incluye nacional con un solo año y evita mezclar tablas", {
  out <- withr::local_tempdir()
  x <- obs_media(dsgn_2024, var = "edad", des = "sexo", sig = TRUE,
                 save_xlsx = FALSE, verbose = FALSE)
  path <- obs_export(x, out, verbose = FALSE)
  sheet <- openxlsx::read.xlsx(path, sheet = "2_sexo", colNames = FALSE)
  expect_true(any(sheet == "Test contra estimación nacional:", na.rm = TRUE))
  expect_error(obs_export(x[1, ], out), "modificado")
  expect_error(obs_tests(dplyr::mutate(x, media_1 = 0)), "modificado")
  simple <- obs_export(x[1, ], out, "simple", formato = FALSE, verbose = FALSE)
  expect_equal(nrow(openxlsx::read.xlsx(simple)), 1L)
})

test_that("los bloques conservan contrastes entre bloques y contra el nacional", {
  d <- srvyr::as_survey_design(data.frame(
    g = rep(sprintf("g%02d", 1:33), each = 40), h = rep(1:2, 660),
    y = rep(1:40, 33) + rep(1:33, each = 40) / 10, w = 1), weights = w)
  x <- obs_media(d, var = "y", des = c("g", "h"), sig = TRUE,
                 save_xlsx = FALSE, verbose = FALSE)
  fit <- survey::svyby(~y, ~g, d, survey::svymean, covmat = TRUE)
  delta <- survey::svycontrast(fit, c(g01 = 1, g33 = -1))
  expected <- 2 * pt(-abs(as.numeric(coef(delta) / survey::SE(delta))), 39)
  expect_equal(obs_tests(x)$intra_year$g[[1]][[2]][33], expected)
  expect_true(all(is.finite(obs_tests(x)$against_national$g__h$p_value_1)))
})
