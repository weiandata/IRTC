## Enumerate category probabilities directly from the design and coefficients.
## These small grid fixtures have one dimension and a common normal prior.
reference_grid_deviance <- function(fit) {
    nodes <- fit$control$nodes
    prior <- dnorm(nodes, mean=fit$beta[1, 1], sd=sqrt(fit$variance[1, 1]))
    prior <- prior / sum(prior)
    x <- fit$resp
    likelihood <- matrix(1, nrow(x), length(nodes))
    for (j in seq_len(ncol(x))) {
        intercept <- as.vector(fit$A[j, , ] %*% fit$xsi$xsi)
        logits <- outer(fit$B[j, , 1], nodes) + intercept
        probability <- apply(logits, 2, function(eta) {
            values <- exp(eta - max(eta))
            values / sum(values)
        })
        rows <- which(!is.na(x[, j]))
        likelihood[rows, ] <- likelihood[rows, , drop=FALSE] *
            probability[x[rows, j] + 1L, , drop=FALSE]
    }
    -2 * sum(fit$person$pweight * log(likelihood %*% prior))
}
