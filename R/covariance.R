# Joint Taylor covariance, including overlapping domains and the national total.
.significance_covariance <- function(designs, tables, type, var, des, filt,
                                     rm_na_var, ratio_vars = NULL,
                                     porcentaje = FALSE) {
  if (type == "quantile") {
    warning("Los contrastes de cuantiles dentro del mismo dise\u00f1o no est\u00e1n disponibles; sus p-valores son NA.",
            call. = FALSE)
    return(NULL)
  }
  purrr::map(designs, function(design) {
    if (!is.null(filt)) design <- srvyr::filter(design, !!rlang::parse_expr(filt))
    vars <- if (type == "ratio") unlist(ratio_vars) else var
    if (rm_na_var || type != "prop") {
      design <- srvyr::filter(design, dplyr::if_all(dplyr::all_of(vars), ~ !is.na(.x)))
    }
    data <- design$variables
    labels <- lapply(data[unique(c(des, if (type == "prop") var))],
                     function(x) as.character(haven::as_factor(x)))
    weight <- as.numeric(stats::weights(design, type = "sampling"))
    n <- nrow(data)
    influence <- function(row, groups) {
      domain <- rep(TRUE, n)
      for (g in groups) {
        value <- as.character(row[[g]])
        domain <- domain & if (is.na(value)) is.na(labels[[g]]) else
          !is.na(labels[[g]]) & labels[[g]] == value
      }
      if (!any(domain)) return(rep(NA_real_, n))
      y <- if (type == "prop") {
        value <- as.character(row[[var]])
        as.numeric(if (is.na(value)) is.na(labels[[var]]) else
          !is.na(labels[[var]]) & labels[[var]] == value)
      } else data[[if (type == "ratio") ratio_vars$num else var]]
      if (type == "total") return(as.numeric(domain) * y)
      z <- if (type == "ratio") data[[ratio_vars$den]] else rep(1, n)
      denominator <- sum(weight[domain] * z[domain])
      if (!is.finite(denominator) || denominator == 0) return(rep(NA_real_, n))
      estimate <- sum(weight[domain] * y[domain]) / denominator
      scale <- if (type == "prop" && porcentaje) 100 else 1
      as.numeric(domain) * (y - estimate * z) / denominator * scale
    }
    purrr::imap(tables, function(table, combo) {
      groups <- if (combo == "nac") character() else strsplit(combo, "__", fixed = TRUE)[[1]]
      size <- nrow(table)
      intra <- if (length(groups) <= 1L) matrix(NA_real_, size, size)
      national <- rep(NA_real_, size)
      ref <- if (type == "prop") match(table[[var]], tables$nac[[var]]) else rep(1L, size)
      width <- max(1L, min(32L, floor(2^21 / max(n, 1L))))
      blocks <- split(seq_len(size), ceiling(seq_len(size) / width))
      # Only simple breakdowns need all pairwise contrasts.
      for (i in seq_along(blocks)) {
        rows <- blocks[[i]]
        for (j in if (is.null(intra)) i else seq_len(i)) {
          cols <- blocks[[j]]
          ids <- union(rows, cols)
          refs <- if (i == j && length(groups)) unique(ref[rows][!is.na(ref[rows])])
          values <- c(lapply(ids, function(k) influence(table[k, ], groups)),
                      lapply(refs, function(k) influence(tables$nac[k, ], character())))
          valid <- vapply(values, function(x) length(x) > 0 && all(is.finite(x)), logical(1))
          cov <- matrix(NA_real_, length(values), length(values))
          if (any(valid)) {
            x <- do.call(cbind, values[valid])
            colnames(x) <- paste0("contrast", which(valid))
            cov[valid, valid] <- stats::vcov(survey::svytotal(x, design))
          }
          if (!is.null(intra)) {
            intra[rows, cols] <- cov[match(rows, ids), match(cols, ids)]
            intra[cols, rows] <- t(intra[rows, cols, drop = FALSE])
          }
          if (length(refs)) {
            national[rows] <- cov[cbind(seq_along(rows), length(ids) + match(ref[rows], refs))]
          }
        }
      }
      list(intra = intra, national = national)
    })
  })
}
