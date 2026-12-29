# Shared extractors for published-value checks.

jcr_model_stat <- function(object, model, term, statistic, channel = NULL) {
  fit <- object[[model]]
  if (identical(statistic, "nobs")) {
    return(as.numeric(fit$nobs))
  }
  if (inherits(fit, "jcr_relogit")) {
    b <- unname(fit$coefficients[[term]])
    se <- unname(fit$se[[term]])
  } else {
    ch <- as.character(channel)
    b <- unname(fit$coefficients[ch, term])
    se <- unname(fit$se[ch, term])
  }
  switch(
    statistic,
    coef = b,
    z = abs(b / se),
    stop("Unknown model statistic: ", statistic, call. = FALSE)
  )
}

substantive_extract_from_truth <- function(object, truth, channel_col = FALSE) {
  vapply(seq_len(nrow(truth)), function(i) {
    channel <- NULL
    if (isTRUE(channel_col) && "channel" %in% names(truth)) {
      channel <- truth$channel[[i]]
      if (is.na(channel) || !nzchar(as.character(channel))) {
        channel <- NULL
      }
    }
    if ("variable" %in% names(truth) && !("model" %in% names(truth))) {
      return(jcr_tab5_stat(object, truth$variable[[i]], truth$statistic[[i]]))
    }
    jcr_model_stat(
      object,
      truth$model[[i]],
      truth$term[[i]],
      truth$statistic[[i]],
      channel = channel
    )
  }, numeric(1))
}

jcr_tab5_stat <- function(object, variable, statistic) {
  row <- object[object$id == variable, , drop = FALSE]
  switch(
    statistic,
    n = row$N[[1]],
    mean = row$Mean[[1]],
    min = row$Min[[1]],
    max = row$Max[[1]],
    stop("Unknown Table 5 statistic: ", statistic, call. = FALSE)
  )
}
