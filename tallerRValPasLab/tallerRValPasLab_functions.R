# Materia: Cálculo Actuarial para Personas
# Examen Casero 1
# Universidad La Salle México
# Profesor: José Enrique Pérez Salvador

calc_qx_u <- function(qx_prime, other_qx_prime) {
  # Purpose: Compute qx under uniform distribution assumption
  # qx_prime: vector of qx' for the decrement of interest
  # other_qx_prime: matrix of qx' for the other decrements (each column corresponds to a decrement, each row to an age) # nolint
  qx_u <- unlist(lapply(
    seq_len(length(qx_prime)),
    function(i) {
      qxt.fromQxprime(
        qx.prime       = qx_prime[i],
        other.qx.prime = other_qx_prime[i, ]
      )
    }
  ))
  qx_u
}

build_mdt <- function(radix, nd, max_len, qx_df) {
  # Purpose: It returns a multiple decrement table
  # radix: initial number of lives
  # nd: number of decrements
  # max_len: maximum length of the table
  # qx_df: data frame with dependent decrement rates for each decrement
  # qx_df must contain nd columns of decrement rates: qx1, qx2, ..., qx_nd
  # qx_df columns assumed ordered qx1, qx2, ...
  # Create dynamic column names
  sqd <- 1:nd
  dnames <- paste0("d", sqd)
  # Initialize data frame
  mdt_df <- data.frame(
    lx = numeric(max_len),
    setNames(as.data.frame(matrix(0, nrow = max_len, ncol = nd)), dnames)
  )
  # Set initial lx
  mdt_df$lx[1] <- radix
  # Build table
  sqlen <- 1:(max_len - 1)
  for (i in sqlen) {
    # Compute each decrement dynamically
    for (k in sqd) {
      qx_col <- qx_df[[k]]
      mdt_df[i, dnames[k]] <- round(mdt_df$lx[i] * qx_col[i], 0)
    }
    # Sum all decrements
    total_decrements <- sum(mdt_df[i, dnames])
    # Next lx
    mdt_df$lx[i + 1] <- mdt_df$lx[i] - total_decrements
  }
  # Return a multiple decrement table
  mdt_tbl <- new("mdt", table = mdt_df, name = "Multiple Decrement Table")
  mdt_tbl
}
