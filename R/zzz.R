.onLoad <- function(...) {
  # match() and %in% (mtfrm() was added in R 4.2.0)
  if (exists("mtfrm", baseenv(), inherits = FALSE)) {
    registerS3method("mtfrm", "fraction", mtfrm.fraction, envir = baseenv())
  }
}

# FALSE where 64-bit integers are used for calculations, see src/rhind.c
has_int128 <- function() .Call(C_frac_has_int128)
