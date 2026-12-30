# The inverse of an information matrix, whatever the units of the predictors.

# The inverse of the information `H`, NA when it is singular. It is put at unit
# diagonal first, where the units of the predictors leave the condition and the
# signs of the eigenvalues alone: the correlation of the coefficients makes
# them. The tolerance is that of lm() on a design (1e-7), squared.
.inverse_information <- function(H) {
  s <- .unit_diagonal(H)
  V <- tryCatch(s * solve(s * H, tol = 1e-14), error = function(e) NA_real_ * H)
  (V + t(V)) / 2
}

# What multiplies the matrix `H` to put it at unit diagonal.
.unit_diagonal <- function(H) tcrossprod(1 / sqrt(abs(diag(H))))
