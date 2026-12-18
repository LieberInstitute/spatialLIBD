#' Combine multiple continuous variables by averaging Z scores
#'
#' To summarize multiple features, each is normalized to represent a Z-score.
#' Scores are averaged to return a single vector.
#'
#' @param cont_mat A \code{matrix()} with spots as rows and 2 or more continuous
#' variables as columns.
#' @param call An environment used by \code{cli::cli_abort()} and
#' \code{cli::cli_warn()} to report the function that the user called.
#' Defaults to \code{rlang::caller_env()}.
#'
#' @return A \code{numeric()} vector with one element per spot, summarizing the
#' multiple continuous variables.
#'
#' @author Nicholas J. Eagles
#' @import MatrixGenerics
#' @family functions for summarizing expression of multiple continuous variables simultaneously
#' @keywords internal
multi_gene_z_score <- function(cont_mat, call = rlang::caller_env()) {
    #   Z-score calculation requires at least 1 feature with nonzero variance.
    #   Verify this and drop any zero-variance features
    good_indices <- which(colSds(cont_mat, na.rm = TRUE) != 0)
    if (length(good_indices) < 1) {
        cli::cli_abort(
            c(
                "After dropping features with no expression variation, no
                features were left.",
                "i" = "This error can occur when using data from only 1 spot."
            ),
            call = call
        )
    }
    if (ncol(cont_mat) - length(good_indices) > 0) {
        dropped <- colnames(cont_mat)[-good_indices]
        cli::cli_warn(
            "Dropping feature{?s} {.val {dropped}} which {?has/have} no
            expression variation.",
            call = call
        )
    }
    cont_mat <- cont_mat[, good_indices, drop = FALSE]

    #   For each spot, average Z-scores across all features
    cont_z <- (cont_mat - rep(colMeans(cont_mat, na.rm = TRUE), each = nrow(cont_mat))) /
        rep(colSds(cont_mat, na.rm = TRUE), each = nrow(cont_mat))
    z_vec <- rowMeans(cont_z, na.rm = TRUE)

    return(z_vec)
}
