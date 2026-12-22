.attach_result <- function(result, tables, tests, type, report, stem, suffix) {
  attr(result, "dosr") <- list(original = as.list(result), tables = tables, tests = tests, type = type,
                               report = report, stem = stem, suffix = suffix)
  result
}

.result_info <- function(x, check = TRUE) {
  info <- attr(x, "dosr", exact = TRUE)
  if (is.null(info)) stop("Se requiere un resultado de obs_*().", call. = FALSE)
  attr(x, "dosr") <- NULL
  if (check && !identical(as.list(x), info$original)) {
    stop("El resultado fue modificado. Use el original para consultar pruebas o exportar con formato.", call. = FALSE)
  }
  info
}

#' Consultar pruebas de significancia
#'
#' @param x Resultado original de una función `obs_*`.
#' @return Lista con `intra_year`, `against_last_year` y `against_national`.
#'   Devuelve `NULL` si el resultado se calculó con `sig = FALSE`.
#' @export
obs_tests <- function(x) .result_info(x)$tests

#' Exportar un resultado sin recalcular
#'
#' @param x Resultado de una función `obs_*`. Con `formato = FALSE` se admite
#'   una tabla filtrada que conserve los atributos del resultado.
#' @param dir Directorio de salida.
#' @param filename Nombre del archivo; por defecto usa el nombre automático.
#' @param formato Si `TRUE`, incluye las tablas de formato y las pruebas.
#' @param verbose Mostrar la ruta del archivo generado.
#' @return Ruta del archivo generado (invisiblemente). Sobrescribe el archivo
#'   si ya existe. El resultado puede guardarse con `saveRDS()` y exportarse
#'   después de recuperarlo con `readRDS()`, sin conservar el diseño original.
#' @export
obs_export <- function(x, dir, filename = NULL, formato = TRUE, verbose = TRUE) {
  info <- .result_info(x, check = formato)
  validate_dir(dir)
  path <- .build_excel_path(dir, info$stem, info$suffix, filename)
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  attr(x, "dosr") <- NULL
  if (formato) {
    renderer <- switch(info$type, prop = generate_prop_report,
                       mean = generate_mean_report, total = generate_total_report,
                       ratio = generate_ratio_report, quantile = generate_quantile_report)
    do.call(renderer, c(list(hojas_list = info$tables, filename = path,
                            designs = NULL, consolidated_df = x,
                            lista_tests = info$tests, verbose = verbose), info$report))
  } else {
    .save_simple_xlsx(dir, path, x, verbose)
  }
  invisible(path)
}
