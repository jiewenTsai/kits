\name{kits_marginal_rel}
\alias{kits_marginal_rel}
\title{Marginal and Bechger Reliability of Abilities and Total-Score Omega}
\usage{
kits_marginal_rel(data, item, ...)
}
\arguments{
\item{data}{Responses of one group (for example one wave), as in \code{\link{kits_subj}}.}

\item{item}{The item parameters: a \code{\link{kits_item}} result (or its \code{fit}), a \code{\link{kits_omni}}, or a data.frame with \code{item_id}, \code{item_score}, \code{beta}.}

\item{...}{Not used: an argument the function does not have stops with an error (class \code{kits_error_input}).}
}
\value{
A one-row data.frame (class \code{kits_marginal_rel}) containing \code{n}, \code{n_items}, \code{n_patterns}, \code{mean}, \code{sd}, \code{marginal}, \code{bechger}, \code{var_wle}, \code{error_var} (\code{(1 - bechger) * var_wle} for WLE single-indicator SEM), \code{zero}, \code{perfect}, \code{converged}, \code{alpha}, \code{omega}, \code{n_complete}, \code{var_sum}, and \code{error_var_omega} (\code{(1 - omega) * var_sum} for sum-score single-indicator SEM).
}
\description{
Computes the marginal reliability, Bechger WLE reliability, and classical test theory total-score reliability (alpha and McDonald's omega) together with their single-indicator (SI) error variances.
}
\seealso{
\code{\link{kits_subj}}, \code{\link{kits_item}}
}
