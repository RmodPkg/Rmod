# Tests for the MCP (minmax) handling of Rmod:::findroot

f_mb = function(x, .compJac = TRUE) { # 0.5 - x: marginal benefit convention
  r = 0.5 - x
  attr(r, "jac") = matrix(-1, 1, 1)
  return(r)
}
f_wrong = function(x, .compJac = TRUE) { # x - 0.5: wrong sign for a lower bound
  r = x - 0.5
  attr(r, "jac") = matrix(1, 1, 1)
  return(r)
}

lower = data.frame("var" = 1, "slack.eq" = 1, "min" = 0.9, "max" = Inf, "slack.oth" = FALSE)
upper = data.frame("var" = 1, "slack.eq" = 1, "min" = -Inf, "max" = 0.1, "slack.oth" = FALSE)

# lower bound binding, from above and below
for (x0 in c(2.0, 0.5)) {
  out = Rmod:::findroot(f_mb, x0, lower, verbose = "error_only")
  expect_equal(out$terminated, "small.resid")
  expect_equal(out$root, 0.9)
  expect_equal(out$iter, 1)
}

# upper bound binding (f = 0.5 - x >= 0 at x = 0.1), from above and below
for (x0 in c(2.0, -1.0)) {
  out = Rmod:::findroot(f_mb, x0, upper, verbose = "error_only")
  expect_equal(out$terminated, "small.resid")
  expect_equal(out$root, 0.1)
}

# unconstrained, non-binding constraint
out = Rmod:::findroot(f_mb, 2.0, verbose = "error_only")
expect_equal(out$root, 0.5)
out = Rmod:::findroot(f_mb, 2.0, data.frame("var" = 1, "slack.eq" = 1, "min" = 0.0, "max" = 5.0, "slack.oth" = FALSE), verbose = "error_only")
expect_equal(out$root, 0.5)

# wrong sign: no convergence and a warning (lower and upper bound)
expect_warning({out = Rmod:::findroot(f_wrong, 2.0, lower, maxiter = 20L, verbose = "error_only")}, "slack equation")
expect_equal(out$terminated, "max.iter")
expect_warning({out = Rmod:::findroot(f_wrong, 2.0, upper, maxiter = 20L, verbose = "error_only")}, "slack equation")
expect_equal(out$terminated, "max.iter")
