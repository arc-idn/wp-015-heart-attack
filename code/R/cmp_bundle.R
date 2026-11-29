# Rscript cmp_bundle.R <reference.rds> : compare list A (built in this session by 01+02) with a reference bundle.
# Per object: SAME (values and row order), ORDER (same values, different row order), DIFF.
cmp_bundle <- function(A, ref) {
  f64 <- function(x) {
    if (is.data.frame(x)) {
      x <- as.data.frame(x)
      x[] <- lapply(x, function(c) if (inherits(c, "integer64")) as.numeric(c) else if (is.factor(c)) as.character(c) else c)
    }
    x
  }
  norm <- function(x) {
    x <- f64(x)
    if (is.data.frame(x)) {
      rownames(x) <- NULL
      x[] <- lapply(x, function(c) if (is.integer(c)) as.numeric(c) else c)
    }
    x
  }
  sorted <- function(x) {
    if (!is.data.frame(x) || !nrow(x)) {
      return(x)
    }
    x <- x[do.call(order, unname(as.list(x))), , drop = FALSE]
    rownames(x) <- NULL
    x
  }
  res <- vapply(setdiff(names(ref), "meta"), function(k) {
    a <- norm(A[[k]])
    b <- norm(ref[[k]])
    if (is.null(a)) {
      return("MISSING")
    }
    if (isTRUE(all.equal(a, b, check.attributes = FALSE, tolerance = 1e-9))) {
      return("SAME")
    }
    if (isTRUE(all.equal(sorted(a), sorted(b), check.attributes = FALSE, tolerance = 1e-9))) {
      return("ORDER")
    }
    "DIFF"
  }, "")
  print(table(res))
  if (any(res != "SAME")) print(res[res != "SAME"])
  invisible(res)
}
