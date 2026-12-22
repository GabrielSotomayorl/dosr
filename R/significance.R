# ---------------------------------------------------------------------------- #
# Archivo: significance.R
# ---------------------------------------------------------------------------- #

.perform_t_test <- function(est1, se1, gl1, est2, se2, gl2, covariance = 0) {
  if (any(!is.finite(c(est1, se1, gl1, est2, se2, gl2, covariance))) ||
      min(se1, se2) < 0 || min(gl1, gl2) <= 0) return(NA_real_)
  variance <- se1^2 + se2^2 - 2 * covariance
  tolerance <- 64 * .Machine$double.eps * max(se1^2, se2^2, abs(covariance))
  if (variance < -tolerance) return(NA_real_)
  if (variance <= tolerance) return(if (est1 == est2) 1 else NA_real_)
  2 * stats::pt(abs(est1 - est2) / sqrt(variance),
                df = min(gl1, gl2), lower.tail = FALSE)
}

.calculate_intra_year_tests <- function(df, main_var, group_vars = character(0), est_col, se_col, gl_col, covariance = NULL) {
  df$.test_row <- seq_len(nrow(df))
  df_clean <- df %>% dplyr::filter(!is.na(.data[[main_var]]))
  if (length(group_vars) > 0) {
    df_clean <- df_clean %>%
      dplyr::filter(!dplyr::if_any(dplyr::all_of(group_vars), ~ is.na(.x) | .x == ""))
  }
  if (nrow(df_clean) < 2) return(NULL)

  id_cols <- unique(c(group_vars, main_var))
  display_keys <- df_clean %>%
    dplyr::select(dplyr::any_of(id_cols)) %>%
    dplyr::mutate(dplyr::across(dplyr::everything(), ~ as.character(.x)))

  if (ncol(display_keys) == 0) return(NULL)

  column_labels <- purrr::pmap_chr(display_keys, function(...) {
    parts <- as.character(c(...))
    parts <- parts[!is.na(parts) & parts != ""]
    if (length(parts) == 0) return(main_var)
    paste(parts, collapse = "\n")
  }) %>%
    make.unique()

  pairs <- utils::combn(seq_len(nrow(df_clean)), 2, simplify = FALSE)

  p_values <- purrr::map_dbl(pairs, ~ .perform_t_test(
    est1 = df_clean[[est_col]][.x[1]], se1 = df_clean[[se_col]][.x[1]], gl1 = df_clean[[gl_col]][.x[1]],
    est2 = df_clean[[est_col]][.x[2]], se2 = df_clean[[se_col]][.x[2]], gl2 = df_clean[[gl_col]][.x[2]],
    covariance = if (is.null(covariance)) NA_real_ else
      covariance[df_clean$.test_row[.x[1]], df_clean$.test_row[.x[2]]]
  ))

  mat <- matrix(
    NA_real_,
    nrow = nrow(df_clean),
    ncol = nrow(df_clean),
    dimnames = list(column_labels, column_labels)
  )
  for (i in seq_along(pairs)) {
    p <- pairs[[i]]
    mat[p[2], p[1]] <- p_values[i]
  }
  diag(mat) <- 0

  mat_df <- as.data.frame(mat, check.names = FALSE)
  mat_df <- dplyr::bind_cols(display_keys, mat_df)
  names(mat_df)[(ncol(display_keys) + 1):ncol(mat_df)] <- column_labels

  if (length(group_vars) > 0) {
    for (grp in group_vars) {
      grp_values <- mat_df[[grp]]
      if (length(grp_values) > 1) {
        dup_idx <- c(FALSE, grp_values[-1] == grp_values[-length(grp_values)])
        mat_df[[grp]][dup_idx] <- ""
      }
    }
  }

  mat_df
}

.drop_all_na_or_empty_key_rows <- function(df, key_cols) {
  if (length(key_cols) == 0 || is.null(df) || nrow(df) == 0) return(df)
  df %>%
    dplyr::filter(
      !dplyr::if_all(
        dplyr::all_of(key_cols),
        ~ is.na(as.character(.x)) | as.character(.x) == ""
      )
    )
}

.filter_out_totals <- function(df, cols) {
  cols <- intersect(cols, names(df))
  if (length(cols) == 0 || is.null(df) || nrow(df) == 0) return(df)
  df %>%
    dplyr::filter(
      !dplyr::if_any(dplyr::all_of(cols), ~ grepl("^Total", as.character(.x), ignore.case = TRUE))
    )
}


# --- Orquestador Principal ---

calculate_significance <- function(hojas_list, sufijo, type, main_var_prop, des_vars, covariance = NULL) {
  est_prefix <- switch(type,
    prop     = "prop",
    mean     = "media",
    total    = "total",
    quantile = "cuantil",
    ratio    = "ratio"
  )
  se_prefix <- "se"
  gl_prefix <- "gl"

  # Key columns to keep in test output tables for a given combo
  get_key_cols <- function(grp_des) {
    if (type == "prop") {
      # Mantener la categoría del indicador inmediatamente antes de los datos,
      # igual que en el tabulado de estimaciones.
      unique(c(grp_des, main_var_prop))
    } else {
      unique(c("variable", "nivel", grp_des))
    }
  }

  all_tests <- list()

  # --- Test 1: Comparaciones Intra-Anuales (cruces de 1 variable; y nac solo en prop) ---
  intra_year_list <- purrr::map(names(hojas_list), function(combo) {
    if (combo == "nac") {
      # A nivel nacional solo aplica comparar categorías en proporciones.
      if (type != "prop") return(NULL)
      grp_des <- character(0)
    } else {
      grp_des <- strsplit(combo, "__", fixed = TRUE)[[1]]
      if (length(grp_des) > 1) return(NULL)
      if (type != "prop" && length(grp_des) == 0) return(NULL)
    }

    main_cmp_var <- if (type == "prop") main_var_prop else grp_des[1]

    purrr::map(sufijo, function(sfx) {
      df <- hojas_list[[combo]]
      if (is.null(df) || nrow(df) < 2) return(NULL)

      est_col <- paste0(est_prefix, "_", sfx)
      se_col  <- paste0(se_prefix,  "_", sfx)
      gl_col  <- paste0(gl_prefix,  "_", sfx)
      if (!all(c(est_col, se_col, gl_col) %in% names(df))) return(NULL)

      .calculate_intra_year_tests(df, main_cmp_var, grp_des, est_col, se_col, gl_col,
                                  covariance[[sfx]][[combo]]$intra)
    }) %>% rlang::set_names(sufijo)
  }) %>% rlang::set_names(names(hojas_list))
  all_tests$intra_year <- purrr::compact(intra_year_list)


  last_sfx <- sufijo[length(sufijo)]

  # --- Test 2: Contra Último Año (all combos: nac, single des, multi_des) ---
  against_last_year_list <- purrr::map(if (length(sufijo) > 1) names(hojas_list) else character(), function(combo) {
    grp_des        <- if (combo == "nac") character(0) else strsplit(combo, "__", fixed = TRUE)[[1]]
    key_cols_combo <- get_key_cols(grp_des)
    filter_cols    <- intersect(key_cols_combo, names(hojas_list[[combo]]))

    df <- hojas_list[[combo]] %>%
      .drop_all_na_or_empty_key_rows(filter_cols) %>%
      .filter_out_totals(filter_cols)
    if (is.null(df) || nrow(df) == 0) return(NULL)

    comparisons <- purrr::compact(purrr::map(sufijo[-length(sufijo)], function(sfx) {
      est_col_last <- paste0(est_prefix, "_", last_sfx)
      se_col_last  <- paste0(se_prefix,  "_", last_sfx)
      gl_col_last  <- paste0(gl_prefix,  "_", last_sfx)
      est_col      <- paste0(est_prefix, "_", sfx)
      se_col       <- paste0(se_prefix,  "_", sfx)
      gl_col       <- paste0(gl_prefix,  "_", sfx)

      if (!all(c(est_col_last, se_col_last, gl_col_last, est_col, se_col, gl_col) %in% names(df))) return(NULL)

      p_values <- purrr::map_dbl(seq_len(nrow(df)), ~ .perform_t_test(
        est1 = df[[est_col_last]][.x], se1 = df[[se_col_last]][.x], gl1 = df[[gl_col_last]][.x],
        est2 = df[[est_col]][.x],      se2 = df[[se_col]][.x],      gl2 = df[[gl_col]][.x]
      ))
      tibble::tibble(!!paste0("p_value_", sfx) := p_values)
    }))

    if (length(comparisons) == 0) return(NULL)
    df_keys <- dplyr::select(df, dplyr::any_of(key_cols_combo))
    dplyr::bind_cols(df_keys, !!!comparisons)
  }) %>% rlang::set_names(if (length(sufijo) > 1) names(hojas_list) else character())
  all_tests$against_last_year <- purrr::compact(against_last_year_list)

  # --- Test 3: Contra Nacional (skip nac; single des and multi_des) ---
  against_national_list <- purrr::map(names(hojas_list), function(combo) {
    if (combo == "nac") return(NULL)
    grp_des        <- strsplit(combo, "__", fixed = TRUE)[[1]]
    key_cols_combo <- get_key_cols(grp_des)
    filter_cols    <- intersect(key_cols_combo, names(hojas_list[[combo]]))

    df          <- hojas_list[[combo]]
    df_nac_base <- hojas_list[["nac"]]
    if (is.null(df) || nrow(df) == 0 || is.null(df_nac_base) || nrow(df_nac_base) == 0) return(NULL)

    comparisons <- purrr::compact(purrr::map(sufijo, function(sfx) {
      est_col <- paste0(est_prefix, "_", sfx)
      se_col  <- paste0(se_prefix,  "_", sfx)
      gl_col  <- paste0(gl_prefix,  "_", sfx)
      if (!all(c(est_col, se_col, gl_col) %in% names(df))) return(NULL)

      p_values <- purrr::map_dbl(seq_len(nrow(df)), ~ {
        df_nac <- if (type == "prop") {
          df_nac_base %>%
            dplyr::filter(as.character(.data[[main_var_prop]]) == as.character(df[[main_var_prop]][.x]))
        } else {
          df_nac_base %>%
            dplyr::filter(as.character(.data[["variable"]]) == as.character(df[["variable"]][.x]))
        }
        if (nrow(df_nac) != 1) return(NA_real_)
        .perform_t_test(
          est1 = df[[est_col]][.x],    se1 = df[[se_col]][.x],    gl1 = df[[gl_col]][.x],
          est2 = df_nac[[est_col]][1], se2 = df_nac[[se_col]][1], gl2 = df_nac[[gl_col]][1],
          covariance = covariance[[sfx]][[combo]]$national[.x] %||% NA_real_
        )
      })
      tibble::tibble(!!paste0("p_value_", sfx) := p_values)
    }))

    if (length(comparisons) == 0) return(NULL)
    df_keys <- dplyr::select(df, dplyr::any_of(key_cols_combo))
    dplyr::bind_cols(df_keys, !!!comparisons)
  }) %>% rlang::set_names(names(hojas_list))
  all_tests$against_national <- purrr::compact(against_national_list)

  return(all_tests)
}
