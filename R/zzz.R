.onLoad <- function(libname, pkgname) {
    .Call(C_init_r_syms)
}

.onUnload <- function(libpath) {
    .Call(C_release_r_syms)
}
