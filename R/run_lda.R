#' Run LDA
#'
#' Compute LDA results.
#' The procedure utilizes \code{\link[MASS]{lda}} from \code{MASS} package.
#'
#' @export
#' @param x_active data frame with active variables observations
#' @param x_supp data frame with supplementary variables observations
#' @param y_group data frame with the grouping variable labels
#' @param flip_cols vector of logical values indicating whether the sign of the
#'  respective LD column needs to be flipped
#' @param idv dataset name (if multiple datasets are analyzed)
#' @returns List of 5: scores, scaling, supp, fit, axis_pct
#' @examples
#' data('witow', package = 'pebbler')
#' dat <- witow
#' roles <- list(active = c('a', 'b', 'c', 'mass'),
#'               group = 'lithotype',
#'               supp = 'hgt_min')
#' run_lda(x_active = scale(dat[roles$active]),
#'         x_supp = dat[roles$supp],
#'         y_group = dat[roles$group],
#'         flip_cols = rep(FALSE, length(roles$active)))
#' @importFrom shiny validate
#' @importFrom shiny need
#' @importFrom MASS lda
#' @importFrom stats predict


run_lda <- function(x_active, x_supp, y_group, flip_cols, idv = NULL) {
  validate(need(ncol(x_active) >= 1, "Need >=1 numeric active variables for LDA."))
  validate(need(!is.null(y_group) && ncol(y_group) > 0, "Choose a grouping variable for LDA."))

  validate(need(nrow(unique(y_group)) >= 2, "Grouping variable needs >=2 classes for LDA."))
  validate(need(nrow(x_active) > ncol(x_active), "Need more observations than variables for LDA."))

  fit <- lda(x = x_active, grouping = t(y_group), CV = FALSE)
  px <- predict(fit)

  s <- as.data.frame(px$x) # scores
  sc <- as.data.frame(fit$scaling) # unstandardized discriminant coefficients

  # check accuracy
  # print(max((abs((x_active - colSums(fit$prior * fit$means)) %*% sc - s))))

  # flip scaling eigenvectors
  for (j in 1:dim(sc)[2]){
    if (flip_cols[j]) {
      sc[, j] <- -sc[, j]
      s[, j] <- -s[, j]
    }
  }

  sc <- add_var_names(sc)

  # calculate supplementary vectors
  supp <- project_supp_vectors(s, x_supp)
  supp <- add_var_names(supp)

  # calculate eigenvalues table
  lda_vals <- fit$svd^2
  lda_pct <- if (length(lda_vals) > 0) lda_vals / sum(lda_vals) * 100 else numeric(0)
  lda_axis_df <- data.frame(
    LD = paste0("LD", seq_along(lda_pct)),
    svd = fit$svd,
    pct = lda_pct
  )

  # add column with original labels
  if (length(y_group) > 0) {
    s <- bind_cols(s, y_group %>% mutate(across(all_of(colnames(y_group)), factor)))
  }

  # add column dataset identifiers
  if (!is.null(idv)) {
    lda_axis_df <- cbind(dataset_id = as.factor(idv), lda_axis_df)
    s <- cbind(dataset_id = as.factor(idv), s)
    sc <- cbind(dataset_id = as.factor(idv), sc)
    if (nrow(supp) > 0) {
      supp <- cbind(dataset_id = as.factor(idv), supp)
    }
  }

  extra <- list(fit = fit, axis_pct = lda_axis_df)

  return(c(list(scores = s,
                scaling = sc,
                supp = supp
  ), extra))
}

add_var_names <- function(v) {
  v <- cbind(original_var = rownames(v), v)
  rownames(v) <- NULL
  return(v)
}
