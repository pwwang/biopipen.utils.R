# Shared generators for the property tests. Pure helper definitions only; the
# tests set the seed themselves and call these to build deterministic cases.

prop_chr_alpha <- function(n, len = 6L) {
    vapply(
        seq_len(n),
        function(i) paste0(sample(letters, len, replace = TRUE), collapse = ""),
        character(1)
    )
}

prop_rand_strings <- function(n, min_len = 1L, max_len = 8L) {
    vapply(seq_len(n), function(i) {
        k <- sample(min_len:max_len, 1L)
        paste0(
            sample(c(letters, LETTERS, 0:9, " ", "_", "-", ".", "/"), k, replace = TRUE),
            collapse = ""
        )
    }, character(1))
}

prop_rand_int <- function(n, min = 1L, max = 10L) {
    sample(seq.int(min, max), n, replace = TRUE)
}

prop_make_counts <- function(ng, nc, seed = 1L) {
    set.seed(seed)
    cnt <- matrix(
        rpois(ng * nc, lambda = 1.5) + 1,
        ng, nc,
        dimnames = list(paste0("G", seq_len(ng)), paste0("C", seq_len(nc)))
    )
    methods::as(cnt, "dgCMatrix")
}
