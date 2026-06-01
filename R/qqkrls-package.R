#' @keywords internal
"_PACKAGE"

#' qqkrls: Quantile-on-Quantile Kernel Regularized Least Squares
#'
#' Implements QQKRLS (Adebayo et al., 2024): for each x-quantile theta,
#' fit KRLS of y on x on the corresponding sub-sample and take the
#' tau-quantile of the pointwise marginal effects as beta(theta, tau).
#' Standard errors come from a paired bootstrap. All plots default to
#' MATLAB Parula.
#'
#' @docType package
#' @name qqkrls-package
NULL
