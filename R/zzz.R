# FALSE where 64-bit integers are used for calculations, see src/rhind.c
has_int128 <- function() .Call(C_frac_has_int128)
