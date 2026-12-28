# functions_dlnm.R -- cross-bases on calendar days for step 11 and 12. Package dlnm (2.4.10) is pinned in renv.lock. If it is not
# installed there, it is read from the library named in DLNM_LIB.
suppressPackageStartupMessages({ library(splines); if (!requireNamespace("dlnm", quietly = TRUE) && nzchar(Sys.getenv("DLNM_LIB"))) .libPaths(c(.libPaths(), Sys.getenv("DLNM_LIB"))); library(dlnm) })
AT <- c(80, 85, 90, 95); REF <- 65
lag_basis <- function(L, nk) { k <- logknots(L, nk); list(fun = "ns", knots = k, intercept = TRUE) }
# value basis of a matrix m (rows = place, columns = days): list of matrices, one per basis column
vb <- function(m, av) { b <- do.call(onebasis, c(list(x = as.vector(m)), av)); lapply(seq_len(ncol(b)), function(k) matrix(b[, k], nrow(m), ncol(m))) }
# cross-basis columns for rows (r, j): sum over lags l = 0..L of basis(value at day j - l + shift) x lag basis
cb_cols <- function(m, av, L, al, r, j, shift = 0, sy_of = NULL, nm = "v") {
  C <- do.call(onebasis, c(list(x = 0:L), al)); B <- vb(m, av); out <- list()
  jj <- lapply(0:L, function(l) { k <- j - l + shift; k[k < 1 | k > ncol(m)] <- NA; if (!is.null(sy_of)) k[!is.na(k) & sy_of[k] != sy_of[j]] <- NA; k })
  for (v in seq_along(B)) { V <- lapply(jj, function(k) B[[v]][cbind(r, k)]); for (q in seq_len(ncol(C))) out[[paste0(nm, "_v", v, "l", q)]] <- Reduce(`+`, lapply(seq_along(V), function(i) V[[i]] * C[i, q])) }
  as.data.table(out)
}
# contrast vectors: effect of value x against the reference, at each lag (rows) and cumulated
lvec <- function(x, ref, av, L, al) { C <- do.call(onebasis, c(list(x = 0:L), al)); b <- do.call(onebasis, c(list(x = c(x, ref)), av)); dv <- b[1, ] - b[2, ]; M <- t(vapply(seq_len(L + 1), function(i) as.vector(vapply(dv, function(z) z * C[i, ], numeric(ncol(C)))), numeric(length(dv) * ncol(C)))); list(lag = M, cum = colSums(M)) }
est_ <- function(L, b, V, Vw, df) { e <- sum(L * b); s <- sqrt(max(0, as.numeric(t(L) %*% V %*% L))); sw <- sqrt(max(0, as.numeric(t(L) %*% Vw %*% L))); tq <- qt(.975, df); data.table(estimate = e, se = s, ci_low = e - tq * s, ci_high = e + tq * s, p = 2 * pt(-abs(e / s), df), p_week = 2 * pt(-abs(e / sw), df)) }
