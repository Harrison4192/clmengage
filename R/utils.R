as_nonempty_character <- function(x) {
  x <- as.character(x)
  x[is.na(x) | trimws(x) == ""] <- NA_character_
  x
}

as_date_strict <- function(x, field) {
  if (inherits(x, "Date")) {
    return(x)
  }
  if (inherits(x, "POSIXt")) {
    return(as.Date(x))
  }
  out <- suppressWarnings(as.Date(x))
  bad <- !is.na(x) & is.na(out)
  if (any(bad)) {
    stop("`", field, "` contains values that cannot be converted to Date.", call. = FALSE)
  }
  out
}

min_date <- function(x) {
  x <- x[!is.na(x)]
  if (length(x)) min(as.Date(x)) else as.Date(NA)
}

max_date <- function(x) {
  x <- x[!is.na(x)]
  if (length(x)) max(as.Date(x)) else as.Date(NA)
}

safe_spearman <- function(x, y) {
  keep <- stats::complete.cases(x, y)
  x <- x[keep]
  y <- y[keep]
  if (length(x) < 3L || length(unique(x)) < 2L || length(unique(y)) < 2L) {
    return(c(estimate = NA_real_, p_value = NA_real_))
  }
  test <- tryCatch(
    suppressWarnings(stats::cor.test(x, y, method = "spearman", exact = FALSE)),
    error = function(e) NULL
  )
  if (is.null(test)) {
    return(c(estimate = NA_real_, p_value = NA_real_))
  }
  c(estimate = unname(test$estimate), p_value = test$p.value)
}

safe_paired_wilcox <- function(before, after) {
  keep <- stats::complete.cases(before, after)
  before <- before[keep]
  after <- after[keep]
  differences <- after - before
  if (length(differences) < 3L || sum(differences != 0) < 3L) {
    return(NA_real_)
  }
  tryCatch(
    suppressWarnings(stats::wilcox.test(after, before, paired = TRUE, exact = FALSE)$p.value),
    error = function(e) NA_real_
  )
}

safe_reach_test <- function(any_before, any_after) {
  before_only <- sum(any_before & !any_after, na.rm = TRUE)
  after_only <- sum(!any_before & any_after, na.rm = TRUE)
  discordant <- before_only + after_only
  if (discordant == 0L) {
    return(NA_real_)
  }
  stats::binom.test(after_only, discordant, p = 0.5)$p.value
}

window_labels <- function(windows) {
  labels <- names(windows)
  if (is.null(labels)) {
    labels <- paste0(as.integer(windows), " days")
  }
  labels[labels == ""] <- paste0(as.integer(windows[labels == ""]), " days")
  labels
}

validate_windows <- function(windows) {
  if (!is.numeric(windows) || !length(windows) || anyNA(windows) || any(windows < 1)) {
    stop("`windows` must contain one or more positive day counts.", call. = FALSE)
  }
  windows <- as.integer(windows)
  names(windows) <- window_labels(windows)
  if (anyDuplicated(windows)) {
    stop("`windows` must contain unique day counts.", call. = FALSE)
  }
  windows
}

normalize_group_vars <- function(group_vars, data) {
  group_vars <- as.character(group_vars)
  missing <- setdiff(group_vars, names(data))
  if (length(missing)) {
    stop("Unknown grouping column(s): ", paste(missing, collapse = ", "), call. = FALSE)
  }
  group_vars
}

drop_missing_groups <- function(data, group_vars) {
  if (!length(group_vars)) {
    return(data)
  }
  data |>
    dplyr::filter(dplyr::if_all(dplyr::all_of(group_vars), ~ !is.na(.x) & as.character(.x) != ""))
}
