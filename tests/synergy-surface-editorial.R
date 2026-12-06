# Standalone base-R regression checks for the surface geometry.
source("R/synergy_gallery.R")
x <- c(0, 1e-9, 1e-8, 1e-7)
y <- c(0, 2e-9, 2e-8, 2e-7)
z <- outer(seq_along(x), seq_along(y), function(a, b) a * 2 - b)
a <- ldj_synergy_surface(x, y, z, dose_scale = "linear")
b <- ldj_synergy_surface(x, y, z, dose_scale = "log")
stopifnot(identical(a$points$z, as.vector(z)), identical(b$points$z, as.vector(z)),
  identical(b$ticks$tick[b$ticks$axis == "A"], x),
  identical(b$ticks$tick[b$ticks$axis == "B"], y),
  all(is.finite(b$points$u)), all(is.finite(b$points$v)),
  nrow(b$faces) == 4L * (length(x) - 1L) * (length(y) - 1L),
  !isTRUE(all.equal(a$points$u, b$points$u)))
z[2, 2] <- NA_real_
missing <- ldj_synergy_surface(x, y, z, dose_scale = "log")
stopifnot(nrow(missing$faces) == 4L * 5L,
  nrow(missing$points) == length(z) - 1L)
flat <- ldj_synergy_surface(x, y, matrix(0, 4, 4), dose_scale = "log")
stopifnot(all(is.finite(flat$ticks$u)), all(is.finite(flat$ticks$v)))
stopifnot(is.null(ldj_synergy_surface(x, y, matrix(NA_real_, 4, 4))))
cat("Surface geometry checks passed\n")
