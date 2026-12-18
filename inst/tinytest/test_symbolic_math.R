# Test: Rmod symbolic math functions

# CRAN-only tests ---------------------

expect_equal(Rmod:::cancel_terms("log(a + b) + log(a + b) * y"), "1 + y")
expect_equal(Rmod:::cancel_terms("(log(a + b) + log(a + b) * y)"), "1 + y")
expect_equal(Rmod:::cancel_terms("a * a + b * a"), "a + b")
expect_equal(Rmod:::cancel_terms("a * a + b * a * w"), "a + b * w")
expect_equal(Rmod:::cancel_terms("1 * a + 2 * a"), "3 * a")
expect_equal(Rmod:::cancel_terms("1 * a + 2 * a + 3 * a"), "6 * a")
expect_equal(Rmod:::cancel_terms("a"), "a")
expect_equal(Rmod:::cancel_terms("(a)"), "a")
expect_equal(Rmod:::cancel_terms("a * a + b * a * (w)"), "a + b * w")
expect_equal(Rmod:::cancel_terms("a * a + b * a * (x * 2 + x * 3)"), "5 * (b * x) + a")
expect_equal(Rmod:::cancel_terms("x * 2 + x * 3"), "5 * x")
expect_equal(Rmod:::cancel_terms("(x * 2 + x * 3)"), "5 * x")
expect_equal(Rmod:::cancel_terms("(x * a + x * b)"), "a + b")

expect_equal(Rmod:::explicit_solve("a * x^b - y", "x"), "(y/a)^(1/b)")
expect_equal(Rmod:::explicit_solve("w^2 * x^(3*k) - y - z", "x"), "((y + z)/w^2)^(1/(3 * k))")
expect_equal(Rmod:::explicit_solve("x", "x"), "0")
expect_equal(Rmod:::explicit_solve("(xx) - z", "xx"), "z")
expect_equal(Rmod:::explicit_solve("x + y", "x"), "-y")
expect_equal(Rmod:::explicit_solve("x + z", "y"), FALSE) # var does not occur
expect_equal(Rmod:::explicit_solve("x^2 + x - y", "x"), FALSE) # quadratic equations not implemented
expect_equal(Rmod:::explicit_solve("x^1.5 + x - y", "x"), FALSE) # not invertible
expect_equal(Rmod:::explicit_solve("x - log(y^2 - z)", "x"), "log(y^2 - z)")
expect_equal(Rmod:::explicit_solve("x - log(y^2 - z)", "y"), "sqrt(exp(x) + z)")
expect_equal(Rmod:::explicit_solve("x1 + x2 - log(y^8 - z)", "y"), "(exp(x1 + x2) + z)^0.125")
expect_equal(Rmod:::explicit_solve("x - log(y^b - z)", "y"), "(exp(x) + z)^(1/b)")
expect_equal(Rmod:::explicit_solve("a0 * log(a1 * exp(x)^b1 + y1)^b0 + y0", "x", FALSE), "log(((exp((-y0/a0)^(1/b0)) - y1)/a1)^(1/b1))")
expect_equal(Rmod:::explicit_solve("a0 * log(a1 * exp(x)^b1 + y1)^b0 + y0", "x"), "(log(exp((-(y0/a0))^(1/b0)) - y1) - log(a1))/b1")
expect_equal(Rmod:::explicit_solve("x * y - z * w", "y"), "w * z/x")
expect_equal(Rmod:::explicit_solve("z * w - x * y", "y"), "w * z/x")
expect_equal(Rmod:::explicit_solve("x * (1 + y)", "y"), "-1")

expect_equal(Rmod:::explicit_solve("L0^sigL * psi - W0*Cons0^(-1/sigC) / P0", "Cons0"), "(L0^sigL * P0 * psi/W0)^-sigC")
expect_equal(Rmod:::explicit_solve("L0^sigL * psi - W0/(Cons0^(1/sigC) * P0)", "Cons0"), "(L0^sigL * P0 * psi/W0)^-sigC")

expect_equal(Rmod:::explicit_solve("a - 1/(b)", "b"), "a^-1")
expect_equal(Rmod:::explicit_solve("a - 1/b/2", "b"), "(2 * a)^-1")
expect_equal(Rmod:::explicit_solve("a - 1/(b * 2)", "b"), "(2 * a)^-1")
