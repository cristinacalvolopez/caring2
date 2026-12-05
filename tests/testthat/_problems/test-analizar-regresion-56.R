# Extracted from test-analizar-regresion.R:56

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "caring2", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
necesita_netcoin_nuevo <- function() {
  skip_if_not(all(c("hideNegative", "hideIsolated") %in% names(formals(netCoin::glmCoin))),
              "hace falta una versión de netCoin con hideNegative e hideIsolated")
}
spec_reg <- function(...) {
  modifyList(list(type = "regresion", dep = c("ingresos", "internet"),
                  vars = c("edad", "genero", "educacion"), weight = "peso"), list(...))
}

# test -------------------------------------------------------------------------
necesita_netcoin_nuevo()
d <- read_any(demo_sav())
s <- spec_reg()
net <- suppressWarnings(net_build(d, s))
gw <- margins_df(d, net, s)
base <- margins_df(d, net, s, contrast = "base")
sin_vs <- margins_df(d, net, s, contrast = "base", vs = FALSE)
expect_equal(gw[[1]][1], "Total")
expect_true(all(c("n", "R²") %in% gw[[1]]))
expect_false(any(grepl("ref[.]", unlist(base))))
expect_lt(nrow(base), nrow(gw))
expect_true(any(grepl(" vs[.] ", base[[1]])))
