# Test: R parser support for non R code

# CRAN-only tests ---------------------

txt_1 = "x^2;y^2\n\n\nz^2;"

txt_2 = "
        K|predet: K[tt+1] = K[tt]*(1-delta) + Inv[tt]
        K|predet: K[tt+1,i,j] = K[tt,i,j]*(1-delta[i]) + Inv[tt,i,j] | i = 1:n | j = 1:m
        X|bounds[0, Inf]: X[tt] = log(Z[tt], base = 2)
        Y|bounds[0, Inf]|slack = X: Y[tt] = if (rho == 0) K[tt]^alpha * L[tt]^(1 - alpha) else (alpha * K[tt]^rho + L[tt]^rho)^(1 / rho); # if/else
        myterm1 := 1/(1 - alpha1); myterm2 := 1/(1 - alpha2);   # old assignment operator
        rho|const = 0.5
        "
txt_3 = "
        X: X[tt] =
            Y[tt] +
            (Z[tt]
            - B[tt])
        "

  # convert to operators
  expect_identical(deparse1(str2lang("`-`(z, `+`(x, `^`(y, 2)))")), "z - (x + y^2)")

  # split expressions
  expect_length(parse(text = txt_1), 3)

  # omit semicolons
  expect_identical(deparse1(parse(text = txt_1)[[2]]), "y^2")

  # parse Rmod model code
  expect_silent(parse(text = txt_2))
  expect_length(parse(text = txt_2), 7)

  # parse line breaks
  expect_silent(parse(text = txt_3))
  expect_length(parse(text = txt_3), 1)

